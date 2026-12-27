{-# LANGUAGE TemplateHaskell #-}

module DAL.Log.ServiceConfigurationSpec where

import DAL.Log.ServiceConfiguration
import Data.Aeson (Value)
import MyPrelude
import Utils.SharedFile (sharedFile)
import Utils.Testing

newtype Cases = Cases {cases :: [Case]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

data Case = Case {name :: Text, entry :: Value, reason :: Maybe Text}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

-- | The sync service is checked against the same cases
-- (SyncServiceTests.swift).
spec_serviceConfiguration :: Spec
spec_serviceConfiguration = do
  let parsed = eitherDecodeStrict $ encodeUtf8 @Text $(sharedFile "service-configuration.json")
  it "has the shared cases" $
    map (length . (.cases)) parsed `shouldSatisfy` either (const False) (> 10)
  for_ parsed \Cases {cases} -> for_ cases \Case {name, entry, reason} ->
    it ("reads the shared entry: " <> unpack name) $
      either Just (const Nothing) (parseEntry entry) `shouldBe` reason
