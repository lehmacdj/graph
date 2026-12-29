-- | Our copy of SQLite (@shared/sqlite@), and that the built programs have it and
-- no other
module DAL.SQLite.LibrarySpec where

import Data.ByteString qualified as B
import MyPrelude
import System.Directory (copyFile, createDirectory, makeAbsolute)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.Info (os)
import System.Posix.Files (setFileMode)
import System.Process.Typed (proc, readProcess, readProcessStdout_, runProcess_, setWorkingDir)
import Utils.Testing

spec_ourSQLite :: Spec
spec_ourSQLite = do
  let sqlite = "../shared/sqlite"
      run script arguments = do
        (code, out, err) <- readProcess (proc ("../scripts/" <> script) arguments)
        pure (code, decodeUtf8 (toStrict (out <> err)) :: Text)
      passes script arguments = do
        (code, text) <- run script arguments
        (code, text) `shouldBe` (ExitSuccess, text)
      failsWith script arguments name = do
        (code, text) <- run script arguments
        code `shouldBe` ExitFailure 1
        text `shouldSatisfy` (("(" <> name <> ")") `isInfixOf`)
  it "is as sqlite.org released it, and a change is noticed" do
    passes "update-sqlite.py" ["--check"]
    let changing name change expected =
          withSystemTempDirectory "sqlite" \dir -> do
            for_ ["sqlite3.c", "sqlite3.h", "SHA3-256"] \each ->
              copyFile (sqlite </> each) (dir </> each)
            readFile (sqlite </> name) >>= writeFile (dir </> name) . change
            failsWith "update-sqlite.py" ["--check", dir] expected
    changing "sqlite3.c" (<> "\n") "hash-differs"
    -- what only the copy of the header in sqlite3.c has, which an update would
    -- otherwise take with its hash
    changing "sqlite3.h" (replaceFirst "#ifdef __cplusplus" "#if 0") "header-differs"

  it "is the only SQLite of ge and of these tests" do
    -- as it was linked: Cabal removes symbols of the installed one, on Linux all
    -- and on macOS those by which a second copy would show
    [dist] <- lines . decodeUtf8 . toStrict <$> readProcessStdout_ (proc "stack" ["path", "--dist-dir"])
    let ge = unpack dist </> "build/ge/ge"
    -- (in ghci this is GHC, and the SQLite is that of direct-sqlite)
    self <- filter ("/graph-test" `isSuffixOf`) . pure <$> getExecutablePath
    for_ (ge : self) \program -> passes "check-sqlite.sh" [program]

  it "is told from the system's, from a second copy and from another version" $
    withSystemTempDirectory "sqlite" \dir -> do
      header <- makeAbsolute sqlite
      let cc arguments = runProcess_ . setWorkingDir dir $ proc "cc" (("-I" <> header) : arguments)
          source name = writeFileUtf8 (dir </> name) . unlines
          check programs = failsWith "check-sqlite.sh" (map (dir </>) programs)
      sourceId <- filter ("#define SQLITE_SOURCE_ID " `isPrefixOf`) . lines <$> readFileUtf8 (sqlite </> "sqlite3.h")
      source "id.h" sourceId
      source "main.c" ["const char *sqlite3_sourceid(void);", "int main(void) { return *sqlite3_sourceid(); }"]
      let copy linkage name text =
            [ linkage <> "int sqlite3_open_v2(void) { return 1; }",
              linkage <> "const char *sqlite3_sourceid(void) { return " <> text <> "; }",
              "int " <> name <> "(void) { return sqlite3_open_v2() + *sqlite3_sourceid(); }"
            ]
      source "copy.c" $ "#include \"id.h\"" : copy "" "first" "SQLITE_SOURCE_ID"
      source "hidden.c" $ "#include \"id.h\"" : copy "static " "second" "SQLITE_SOURCE_ID"
      source "other.c" $ copy "" "other" ("\"" <> otherId <> "\"")
      source "none.c" ["int main(void) { return 0; }"]
      -- the SDK of a Mac has the system's, and a Linux may lack it
      when (os /= "darwin") $ cc ["-shared", "-fPIC", "copy.c", "-o", "libsqlite3.so"]
      cc ["-shared", "-fPIC", "copy.c", "-o", "library"]
      cc ["main.c", "copy.c", "-o", "ours"]
      cc ["main.c", "copy.c", "hidden.c", "-o", "both"]
      cc ["main.c", "other.c", "-o", "other"]
      cc ["main.c", "-L.", "-lsqlite3", "-o", "system"]
      passes "check-sqlite.sh" [dir </> "ours"]
      check ["ours", "library"] "several-sqlite"
      check ["both"] "several-sqlite"
      check ["system"] "system-sqlite"
      check ["ours", "system"] "system-sqlite"
      check ["other"] "other-sqlite"
      cc ["none.c", "-o", "none"]
      check ["none"] "no-sqlite"
      -- one without symbols is known by a message of SQLite, and the source id
      -- alone is only a text
      let withText name text = do
            source (name <> ".c") ["#include \"id.h\"", "const char *text(void) { return " <> text <> "; }"]
            cc ["none.c", name <> ".c", "-o", name]
      withText "stripped" "\"near \\\"%T\\\": syntax error\""
      check ["ours", "stripped"] "no-symbols"
      withText "text" "SQLITE_SOURCE_ID"
      passes "check-sqlite.sh" [dir </> "ours", dir </> "text"]
      check ["ours", "main.c"] "tool-failed"
      -- of a directory, everything in it, and nothing is left out in silence
      let bundle name = createDirectory (dir </> name)
      bundle "bundle"
      check ["bundle"] "no-program"
      copyFile (dir </> "ours") (dir </> "bundle" </> "ours")
      passes "check-sqlite.sh" [dir </> "bundle"]
      bundle ("bundle" </> "closed")
      bracket_
        (setFileMode (dir </> "bundle" </> "closed") 0)
        (setFileMode (dir </> "bundle" </> "closed") 0o700)
        (check ["bundle"] "tool-failed")
      when (os == "darwin") do
        cc ["-arch", "arm64", "main.c", "copy.c", "-o", "arm"]
        cc ["-arch", "x86_64", "main.c", "-lsqlite3", "-o", "intel"]
        cc ["-arch", "x86_64", "-arch", "arm64", "main.c", "copy.c", "-o", "universal"]
        runProcess_ . setWorkingDir dir $ proc "lipo" ["-create", "arm", "intel", "-output", "mixed"]
        passes "check-sqlite.sh" [dir </> "universal"]
        check ["mixed"] "system-sqlite"
  where
    replaceFirst old new bytes =
      let (before, rest) = B.breakSubstring old bytes
       in before <> new <> drop (length old) rest
    -- in two pieces, or this program would seem to have that SQLite as well
    otherId = "2024-01-15 17:01:13 " <> "1066602b2b1976fe58b5150777cced894af17c803e068f5918390d6915b46e1d"
