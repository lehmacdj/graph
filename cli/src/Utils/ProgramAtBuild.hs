-- | What the changes of @ge@ say of the program that wrote them
-- (docs/storage-sync-next/operations.md, "The operation map")
module Utils.ProgramAtBuild
  ( programAtBuild,

    -- * Tests
    spec_programOf,
  )
where

import Language.Haskell.TH (Exp, Q, stringE)
import Language.Haskell.TH.Syntax (addDependentFile, runIO)
import MyPrelude
import System.Directory (createDirectory, doesFileExist)
import System.Process.Typed
import Utils.Testing.External

-- | The name and version of the program, such as @ge 48ab4576+@, as a
-- literal. The module that has it is compiled again when the commit changes.
-- Whether files differ from the commit doesn't do that, so that module needs
-- @-fforce-recomp@.
programAtBuild :: Q Exp
programAtBuild = do
  (program, dependencies) <- runIO (programOf ".")
  traverse_ addDependentFile dependencies
  stringE (unpack program)

-- | The program whose package is in this directory, and the files that change
-- with the commit. The version is the newest commit that this has in common with
-- @main@, with a @+@ if source files differ from it: a private commit above @main@
-- can get a new hash at any time, and then nobody finds it. Without a @main@ it is
-- the commit that is checked out. If no repository has the package, there is only
-- the name, since nobody raises the package's version.
programOf :: FilePath -> IO (Text, [FilePath])
programOf dir =
  -- (a copy that is in a directory of another repository isn't tracked there)
  git ["ls-files", "--error-unmatch", "package.yaml"] >>= \case
    Nothing -> pure ("ge", [])
    Just _ -> do
      common <- git ["merge-base", "HEAD", "refs/heads/main"]
      commit <- maybe (git ["rev-parse", "HEAD"]) (pure . Just) common
      changed <- for commit \full ->
        (<>)
          <$> git (["diff", "--name-only", take 40 full, "--"] <> sources)
          <*> git (["ls-files", "--others", "--exclude-standard", "--"] <> sources)
      -- HEAD names a branch, whose commits only its log shows, or a commit, as
      -- with jj
      files <- for ["HEAD", "logs/HEAD", "refs/heads/main", "packed-refs"] \name ->
        git ["rev-parse", "--path-format=absolute", "--git-path", name]
      existing <- filterM doesFileExist (concatMap lines (catMaybes files))
      pure case (commit, join changed) of
        (Just full, Just differing) ->
          ("ge " <> pack (take 8 full) <> (if null differing then "" else "+"), existing)
        _ -> ("ge", existing)
  where
    git :: [String] -> IO (Maybe String)
    git arguments =
      tryAny (readProcess (proc "git" (["--no-optional-locks", "-C", dir] <> arguments))) <&> \case
        Right (ExitSuccess, out, _) -> Just (unpack (decodeUtf8 (toStrict out)))
        _ -> Nothing
    sources =
      ["app", "src", "../shared", "package.yaml", "graph.cabal", "stack.yaml", "stack.yaml.lock"]
        <> ["effectful-readline", "haskeline", "prettyprinter"]

spec_programOf :: Spec
spec_programOf =
  it "names the commit, and says whether sources differ from it" $
    withSystemTempDirectory "program" \root -> do
      let dir = root </> "cli"
          git arguments = readProcessStdout_ (proc "git" (["-C", root] <> identity <> arguments))
          identity = ["-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false"]
          commit = do
            _ <- git ["add", "."]
            _ <- git ["commit", "--quiet", "--allow-empty", "-m", "x"]
            take 8 . unpack . decodeUtf8 @Text . toStrict <$> git ["rev-parse", "HEAD"]
          program = unpack . fst <$> programOf dir
      createDirectory dir
      createDirectory (dir </> "src")
      writeFile (dir </> "package.yaml") "name: x"
      program `shouldReturn` "ge"
      _ <- git ["init", "--quiet", "--initial-branch=other"]
      program `shouldReturn` "ge"
      first' <- commit
      program `shouldReturn` ("ge " <> first')
      -- another commit of the same sources
      second' <- commit
      second' `shouldNotBe` first'
      program `shouldReturn` ("ge " <> second')
      writeFile (dir </> "notes.md") "no source"
      program `shouldReturn` ("ge " <> second')
      writeFile (dir </> "src" </> "New.hs") "module New where"
      program `shouldReturn` ("ge " <> second' <> "+")
      third <- commit
      program `shouldReturn` ("ge " <> third)
      writeFile (dir </> "package.yaml") "name: y"
      program `shouldReturn` ("ge " <> third <> "+")
      -- what changes with a commit, however HEAD names it
      let stamps = programOf dir >>= traverse readFile . snd
      onBranch <- stamps
      _ <- commit
      stamps >>= (`shouldNotBe` onBranch)
      _ <- git ["checkout", "--quiet", "--detach"]
      detached <- stamps
      _ <- commit
      stamps >>= (`shouldNotBe` detached)
      -- a private commit above main that changes no source, and one that does
      shared <- commit
      _ <- git ["branch", "main"]
      onMain <- stamps
      writeFile (dir </> "notes.md") "private"
      _ <- commit
      program `shouldReturn` ("ge " <> shared)
      writeFile (dir </> "src" </> "New.hs") "module New () where"
      program `shouldReturn` ("ge " <> shared <> "+")
      private <- commit
      program `shouldReturn` ("ge " <> shared <> "+")
      _ <- git ["branch", "--force", "main"]
      program `shouldReturn` ("ge " <> private)
      stamps >>= (`shouldNotBe` onMain)
