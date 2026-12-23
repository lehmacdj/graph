module DAL.FileSystemOperations.WritingSpec where

import Control.DeepSeq (NFData)
import DAL.DirectoryFormat (metadataFile)
import DAL.FileSystemOperations.Data
import DAL.FileSystemOperations.Metadata
import DAL.Interpreters.GraphEditingSpec (directoryContents)
import DAL.RawGraph
import DAL.Serialization (serializeNodeEx)
import Data.Aeson (ToJSON (..))
import Error.UserError
import Models.Connect
import Models.NID
import Models.Node
import MyPrelude
import Utils.Testing

-- | A label that can fail while its node is encoded. (A 'Text' can't: the
-- fields of a node are strict. But a crash can come at any time.)
data FragileLabel = Whole Text | Broken
  deriving (Eq, Ord, Show, Generic, NFData)

instance ToJSON FragileLabel where
  toJSON = \case
    Whole text -> toJSON text
    Broken -> error "broken while it was encoded"

spec_failingWrites :: Spec
spec_failingWrites = do
  let n1 = smallNID 1
      node label = Node n1 mempty (singletonSet (Connect label n1)) ()
      run :: FilePath -> Eff '[RawGraph, Error UserError, IOE] () -> IO (Either String ())
      run dir action =
        try @_ @SomeException
          (runEff . runErrorNoCallStack @UserError $ runRawGraphWithPath dir action)
          <&> \case
            Left e -> Left (show e)
            Right (Left _) -> Left "a user error"
            Right (Right ()) -> Right ()
      -- write the files of a node, and again so that it fails
      leavesTheFiles write failures =
        withSystemTempDirectory "failing-writes" \dir -> do
          write dir (Whole "a") "data" `shouldReturn` Right ()
          before <- directoryContents dir
          length before `shouldBe` 2
          for_ failures \(label, content) -> do
            write dir label content >>= (`shouldSatisfy` isLeft)
            directoryContents dir `shouldReturn` before
      failing = error "failed while it was computed" :: ByteString
  it "leaves a node's file and its data as they were" $
    leavesTheFiles
      ( \dir label content -> run dir do
          -- the first one that fails ends this
          writeNodeData_ n1 "data" content
          writeNodeMetadata_ False (metadataFile dir n1) (node label)
      )
      [(Broken, "data"), (Whole "b", failing)]
  it "leaves the files of a node that is written whole as they were" $
    leavesTheFiles
      (\dir label content -> run dir (liftIO (serializeNodeEx (node label $> Just content) dir)))
      [(Broken, "other"), (Whole "b", failing)]
