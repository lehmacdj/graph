{-# LANGUAGE TemplateHaskell #-}

module DAL.Log.SyncWarningsSpec where

import DAL.Log.SyncWarnings hiding (leastFreeSpace)
import DAL.Log.SyncWarnings qualified as SyncWarnings
import Data.Aeson (Value, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Time (utcToZonedTime)
import MyPrelude
import Utils.SharedFile (sharedFile)
import Utils.Testing

data Cases = Cases {directory :: Text, now :: UTCTime, leastFreeSpace :: Int64, cases :: [Case]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

data Case = Case {name :: Text, state :: Value, warnings :: [Warning]}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

newtype Warning = Warning {ge :: Text}
  deriving stock (Generic)
  deriving anyclass (FromJSON)

syncState :: Value -> Parser SyncState
syncState = withObject "state" \o -> do
  let flag key = o .:? key .!= False
      day = utcToLocalTime utc :: UTCTime -> LocalTime
  isSynced <- o .:? "isSynced" .!= True
  runs <- flag "runs"
  isRetired <- flag "isRetired"
  isDiskFull <- flag "isDiskFull"
  hasLostChanges <- flag "hasLostChanges"
  origin <- o .:? "origin"
  place <- o .:? "place"
  configuredPlace <- o .:? "configured"
  isJoining <- flag "isJoining"
  isFirstSyncPending <- flag "isFirstSyncPending"
  isConfigured <- flag "isConfigured"
  isBucketKnown <- flag "isBucketKnown"
  unreadableEntry <- o .:? "unreadableEntry"
  pausedSince <- fmap day <$> o .:? "pausedSince"
  marks <- o .:? "recoveries" .!= []
  recoveries <- for marks (withObject "mark" \m -> (,) <$> m .: "kind" <*> (day <$> m .: "since"))
  unsent <- o .: "unsent"
  clockOffset <- o .:? "clockOffset"
  lastErrors <- o .:? "lastErrors" .!= []
  failingSince <- fmap (utcToZonedTime utc) <$> o .:? "failingSince"
  notices <- o .:? "notices" .!= []
  invalidChanges <- o .:? "invalidChanges" .!= 0
  pure SyncState {..}

-- | The app and `ge sync status` are checked against the same cases
-- (SyncProblemTests.swift).
spec_syncWarnings :: Spec
spec_syncWarnings = do
  let parsed = eitherDecodeStrict $ encodeUtf8 @Text $(sharedFile "sync-problems.json")
  it "has the shared cases" $ map (length . (.cases)) parsed `shouldSatisfy` either (const False) (> 10)
  it "takes the disk for full at the shared number" $
    map (.leastFreeSpace) parsed `shouldBe` Right SyncWarnings.leastFreeSpace
  for_ parsed \Cases {directory, now, cases} -> for_ cases \Case {name, state, warnings} ->
    it ("warns as in the shared case: " <> unpack name) $
      map (warningsOf directory now) (parseEither syncState state)
        `shouldBe` Right (map (.ge) warnings)
