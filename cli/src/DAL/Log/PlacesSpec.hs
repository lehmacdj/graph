{-# LANGUAGE TemplateHaskell #-}

module DAL.Log.PlacesSpec where

import DAL.Log.Places
import MyPrelude
import System.Directory (createDirectoryIfMissing, createDirectoryLink)
import Utils.SharedFile (sharedFile)
import Utils.Testing

-- | The app and @ge sync@ are checked against the same text (GraphPlacesTests.swift).
spec_sharedWords :: Spec
spec_sharedWords = it "refuses iCloud Drive and network drives and warns of folders in the shared words" do
  let texts = eitherDecodeStrict $ encodeUtf8 @Text $(sharedFile "graph-places.json") :: Either String (Map Text Text)
      get key = either (const Nothing) (lookup key) texts
  (inICloudDrive . unpack <$> get "directory") `shouldBe` get "target-in-icloud"
  (onNetworkDrive . unpack <$> get "directory") `shouldBe` get "target-on-network-drive"
  for_ [(False, "protected-folder"), (True, "protected-folder-in-icloud")] \(synced, key) ->
    (inProtectedFolder synced . unpack <$> get "directory") `shouldBe` get key
  get "directory" `shouldSatisfy` isJust

spec_isWithin :: Spec
spec_isWithin = it "finds what a path is in, through links and also if nothing is there" $
  withSystemTempDirectory "places" \dir -> do
    let outer = dir </> "outer"
    createDirectoryIfMissing True (outer </> "sub")
    createDirectoryIfMissing True (dir </> "outer-not")
    createDirectoryLink (outer </> "sub") (dir </> "link")
    for_ ["outer", "outer/new", "outer/sub/new/deep", "link", "link/new/deep", "outer-not/../outer/new"] \path ->
      ((dir </> path) `isWithin` outer) `shouldReturn` True
    for_ [".", "new", "outer-not/new", "outer-new"] \path ->
      ((dir </> path) `isWithin` outer) `shouldReturn` False
    (outer `isWithin` (dir </> "missing")) `shouldReturn` False
