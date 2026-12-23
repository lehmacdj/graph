-- | Garbage collection: the nodes that the origin doesn't lead to
-- (docs/storage-sync-next/data-conflicts-in-use.md, "Garbage collection")
module DAL.Log.Unreached (unreachedNodes) where

import DAL.Log.Database
import DAL.Log.Merge (isReappeared, redirectsOf)
import DAL.Log.Store
import DAL.SQLite.Database (Connection, SQLData (..), query)
import Graph.Labels (LedToBy (..), Unreached (..))
import Graph.SystemNodes (memberLabelNID)
import Graph.SystemNodes.Shared
import Models.NID
import MyPrelude

-- | The nodes that no path from the origin leads to, by id. It leaves out what
-- is unreached on purpose: the system nodes, labels with their names and
-- descriptions, the nodes that make up the trees of tags, types, extensions and
-- import URLs, and stubs that are nothing but a redirect.
unreachedNodes :: Transaction -> IO [Unreached]
unreachedNodes tx = do
  fromOrigin <- walk [nilNID]
  fromTags <- walk [tagsNID]
  fromOthers <- walk (toList (fixedNodes `difference` setFromList [nilNID, tagsNID]))
  needed <- (<>) <$> labelNodes conn <*> treeNodes conn
  candidates <- (`difference` (fromOrigin <> fixedNodes <> needed)) <$> allNodes conn
  unreached <- filterM (fmap not . isPlainStub) (toList candidates)
  for unreached \n -> do
    tags <- query conn "SELECT 1 FROM node WHERE n = ? LIMIT 1" [nidValue n]
    let ledToBy
          | n `member` fromTags = ATag
          | n `member` fromOthers = AnotherSystemNode
          | otherwise = NoSystemNode
    pure Unreached {node = n, ledToBy, isDeleted = null tags}
  where
    conn = connection tx
    -- the hierarchy of the system nodes leads to all of them, so a walk ends at
    -- the origin and at tags, which have walks of their own
    walk starts =
      nodesFrom
        conn
        ( "WITH RECURSIVE reached(n) AS (VALUES "
            <> intercalate ", " (map (const "(?)") starts)
            <> " UNION SELECT e.o FROM reached r CROSS JOIN edge e ON e.s = r.n"
            <> " WHERE e.o NOT IN (?, ?)) SELECT n FROM reached"
        )
        (map nidValue (starts <> [nilNID, tagsNID]))
    isPlainStub n = do
      redirects <- redirectsOf conn n
      if null redirects then pure False else not <$> isReappeared conn n

-- | The labels, and the nodes with their names and descriptions
labelNodes :: Connection -> IO (Set NID)
labelNodes conn =
  nodesFrom
    conn
    "WITH label(n) AS (SELECT l FROM edge UNION SELECT o FROM edge WHERE s IN (?1, ?2))\
    \ SELECT n FROM label UNION\
    \ SELECT e.o FROM label CROSS JOIN edge e ON e.s = label.n WHERE e.l IN (?3, ?4)"
    (map nidValue [labelsNID, plainLabelsNID, nameLabelNID, descriptionLabelNID])

-- | The nodes of tags, types, extensions and the domains of import URLs, whose
-- members are what is tagged, typed or imported
treeNodes :: Connection -> IO (Set NID)
treeNodes conn =
  nodesFrom
    conn
    "WITH top(n) AS (SELECT o FROM edge WHERE s = ?2 AND l <> ?1)\
    \ SELECT o FROM edge WHERE s IN (?3, ?4, ?5) AND l <> ?1 UNION SELECT n FROM top\
    \ UNION SELECT e.o FROM top CROSS JOIN edge e ON e.s = top.n WHERE e.l <> ?1"
    ( map
        nidValue
        ( memberLabelNID
            : map systemNodeNamed ["mime-types", "file-extensions", "https", "tags"]
        )
    )

tagsNID :: NID
tagsNID = systemNodeNamed "tags"

nodesFrom :: Connection -> Text -> [SQLData] -> IO (Set NID)
nodesFrom conn sql values =
  query conn sql values >>= fmap setFromList . traverse toNID . concat
