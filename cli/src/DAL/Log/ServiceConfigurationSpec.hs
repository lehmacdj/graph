{-# LANGUAGE TemplateHaskell #-}

module DAL.Log.ServiceConfigurationSpec where

import DAL.Log.ServiceConfiguration
import Data.Aeson (Value)
import Data.Attoparsec.Text (parseOnly)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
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
  it "reads fractions and offsets as the same moments as the service" $
    for_ [("2028-02-29T10:05:00Z", 0), ("2028-02-29T00:35:00-09:30", 0), ("2028-03-01T00:05:00.000+14:00", 0), ("2028-02-29T10:05:00.25Z", 0.25)] \(text, more) ->
      parseOnly timeOf text `shouldBe` Right (posixSecondsToUTCTime (1835431500 + more))
