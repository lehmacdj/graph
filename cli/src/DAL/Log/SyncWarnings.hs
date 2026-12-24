{-# LANGUAGE MultiWayIf #-}

-- | What @ge@ warns of when it opens a synced graph
-- (docs/storage-sync-next/commands-and-configuration.md)
module DAL.Log.SyncWarnings (syncWarnings) where

import DAL.Log.Database
import DAL.Log.Wants (engineRuns)
import DAL.SQLite.Database
import Data.Text qualified as T
import MyPrelude

-- | The warnings, none for a local graph. The sync engine records what they
-- are about in the database.
syncWarnings :: LogGraph -> IO [Text]
syncWarnings g =
  handle (throwIO . databaseFailure) $
    graphMode g.database >>= \case
      Local -> pure []
      Synced -> concat <$> sequence [notRunning, clock, lastError, notices]
  where
    notRunning = do
      runs <- engineRuns g.directory
      retired <-
        rows
          "SELECT 1 FROM device WHERE retired_ms IS NOT NULL \
          \  AND device = (SELECT value FROM meta WHERE key = 'device_id')"
      unsent <- number <$> rows "SELECT count(*) FROM change WHERE not_sent = 1"
      pure
        if
          | runs -> []
          | not (null retired) ->
              [ "this device is retired from the graph, so changes made here reach no other device; "
                  <> command "rejoin"
                  <> " makes it a new device (device-retired)"
              ]
          | otherwise ->
              [ "the sync service isn't syncing this graph; "
                  <> counted (fromMaybe 0 unsent) "change" "waits" "wait"
                  <> " to be sent. "
                  <> command "status"
                  <> " says more (sync-service-not-running)"
              ]
    clock = do
      offset <- number <$> state "clock_offset_ms"
      pure
        [ "this device's clock is "
            <> seconds
            <> ( if ms > 0
                   then " ahead of the object storage's, so other devices apply its changes later by about that much"
                   else " behind the object storage's, so it applies other devices' changes later by about that much"
               )
            <> " (clock-offset)"
        | Just ms <- [offset],
          abs ms > maxDrift `div` 2,
          let seconds = tshow (abs ms `div` 1000) <> " s"
        ]
    lastError =
      map (\e -> "syncing the graph failed: " <> e <> " (sync-error)") . text
        <$> state "last_error"
    notices = do
      found <- concatMap lines . text <$> state "notices"
      -- a scan of the log, so only for such a notice
      invalid <-
        if any isInvalid found
          then number <$> rows "SELECT count(*) FROM change WHERE state = 4"
          else pure Nothing
      pure
        [ notice
            <> maybe
              ""
              (\n -> "; " <> counted n "change" "is" "are" <> " invalid (invalid-changes)")
              (guard (isInvalid notice) *> invalid)
            <> ". "
            <> command "dismiss"
            <> " dismisses the notices (sync-notice)"
        | notice <- found
        ]
    isInvalid = ("invalid change: " `isPrefixOf`)
    state key = rows ("SELECT value FROM sync_state WHERE key = '" <> key <> "'")
    rows sql = query g.database sql []
    number found = headMay [n | [SQLInteger n] <- found]
    text found = [t | [SQLText t] <- found]
    command name = "`ge sync " <> name <> " " <> shellWord (pack g.directory) <> "`"
    counted :: Int64 -> Text -> Text -> Text -> Text
    counted n thing one several =
      tshow n <> " " <> thing <> (if n == 1 then " " <> one else "s " <> several)

-- | By how many milliseconds a change's time may be ahead of the clock that
-- applies it (docs/storage-sync-next/operations.md)
maxDrift :: Int64
maxDrift = 60000

-- | A word as a shell takes it, in quotes if it needs any
shellWord :: Text -> Text
shellWord word
  | not (null word) && all (`elem` plain) word = word
  | otherwise = "'" <> T.replace "'" "'\\''" word <> "'"
  where
    plain = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_./:=@%+," :: String
