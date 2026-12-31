-- | What the errors of the system are to the user: what happened, what to do
-- about it, and the code. GraphKit says the same of the same codes
-- (GraphStore/SystemFailure.swift).
module Error.SystemFailure
  ( systemFailure,
    systemReason,
    systemCode,
    unexpectedFailure,
    isFullDisk,
    spec_systemFailure,
  )
where

import Foreign.C.Error
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import MyPrelude
import Utils.Testing.External

-- | With the file that it is about, if the error names one
systemFailure :: IOException -> Text
systemFailure e
  | ioe_type e == UserError = unexpectedFailure (pack (ioe_description e))
  | Just path <- ioe_filename e = "can't use " <> pack path <> ": " <> systemReason e
  | otherwise = systemReason e

-- | For where the file is named already
systemReason :: IOException -> Text
systemReason e = meaning <> " (" <> systemCode e <> ")"
  where
    meaning = fromMaybe unknown (ofFile <|> (ofErrno meanings =<< ioe_errno e))
    -- a connection fails with these too
    ofFile = guard (isJust (ioe_filename e)) *> (ofErrno meaningsForFiles =<< ioe_errno e)
    unknown = "the system could not do it: " <> pack (ioe_description e)
    ofErrno known code = snd <$> find ((== Errno code) . fst) known

-- | The codes are those of @sys/errno.h@
meanings :: [(Errno, Text)]
meanings =
  [ (eNOSPC, "the disk is full; free some space and try again"),
    (eDQUOT, "the space that this user may take on the disk is used up; free some and try again"),
    (eROFS, "its disk can only be read; use another place"),
    (eACCES, "there is no permission for it"),
    (ePERM, "the system doesn't permit it"),
    (eNOENT, "it isn't there"),
    (eNOTDIR, "a part of its path is no directory"),
    (eISDIR, "it is a directory"),
    (eEXIST, "there is something of that name already"),
    (eNAMETOOLONG, "its name is too long"),
    (eIO, "its disk could not read or write it, and may be failing or gone"),
    (eNXIO, "its disk is gone; connect it and try again"),
    (eNODEV, "its disk is gone; connect it and try again"),
    (eMFILE, "too many files are open; close some programs and try again"),
    (eNFILE, "too many files are open; close some programs and try again"),
    (eNOEXEC, "it is no program that this computer can run")
  ]

-- | What codes mean where a file is read (read(2) of macOS)
meaningsForFiles :: [(Errno, Text)]
meaningsForFiles =
  [ (eDEADLK, "its content is only in iCloud, and the system lets this program download nothing; download it in Finder and try again"),
    (eTIMEDOUT, "its content is in iCloud or on a network drive, and didn't come in time; check the connection and try again")
  ]

-- | The code by which the error can be looked up, for parentheses
systemCode :: IOException -> Text
systemCode e = (if isFullDisk e then "disk-full, " else "") <> code
  where
    -- the runtime has errors of its own, which have no number
    code = maybe (tshow (ioe_type e)) (("errno " <>) . tshow) (ioe_errno e)

-- | Not 'isFullError', which is also true for too many open files
isFullDisk :: IOException -> Bool
isFullDisk e = (Errno <$> ioe_errno e) == Just eNOSPC

-- | What nothing here has words for, with the message that it has
unexpectedFailure :: Text -> Text
unexpectedFailure message =
  "the command failed unexpectedly (uncaught-exception): " <> message

spec_systemFailure :: Spec
spec_systemFailure = do
  let failing errno path = errnoToIOError "openBinaryFile" errno Nothing path
  it "says what each code means, and what to do" do
    systemFailure (failing eNOSPC (Just "/g/a"))
      `shouldBe` "can't use /g/a: the disk is full; free some space and try again (disk-full, errno 28)"
    systemFailure (failing eACCES (Just "/g/a"))
      `shouldBe` "can't use /g/a: there is no permission for it (errno 13)"
    systemReason (failing eROFS (Just "/g/a"))
      `shouldBe` "its disk can only be read; use another place (errno 30)"
    systemFailure (failing eIO Nothing)
      `shouldBe` "its disk could not read or write it, and may be failing or gone (errno 5)"
  it "names iCloud for a file whose content is only there, and for nothing else" $
    for_ [eDEADLK, eTIMEDOUT] \errno -> do
      unpack (systemFailure (failing errno (Just "/g/a"))) `shouldContain` "in iCloud"
      unpack (systemFailure (failing errno Nothing)) `shouldNotContain` "in iCloud"
  it "gives the system's text and the number of a code without words" do
    -- (which is another one on Linux than on macOS)
    let Errno number = eNOTEMPTY
    systemFailure (failing eNOTEMPTY (Just "/g"))
      `shouldBe` "can't use /g: the system could not do it: Directory not empty (errno "
      <> tshow number
      <> ")"
  it "gives the kind of an error without a code" $
    systemFailure (IOError Nothing InvalidArgument "hGetContents" "cannot decode byte 255" Nothing (Just "/g/a"))
      `shouldBe` "can't use /g/a: the system could not do it: cannot decode byte 255 (invalid argument)"
  it "names no function in any of them" $
    for_ (map fst (meanings <> meaningsForFiles)) \errno ->
      unpack (systemFailure (failing errno (Just "/g/a"))) `shouldNotContain` "openBinaryFile"
