-- | This module implements commands.
--
-- Style guide for commands for the future:
-- All commands and paths are interpreted relative to the current location
-- We can reintroduce the ability to execute commands relative to a different
-- location later via an `at` command that changes the location and then
-- changes it back.
-- This means that new nodes created and edges created etc start/end at the
-- current node
-- Commands that act on nodes should also act on at least deterministic
-- paths and if possible nondeterministic paths too
--
-- Every path argument is a 'ParsedPath': its directives (@%targets(…)@,
-- @%last@, @%history(n)@, URLs) are expanded when the command runs,
-- relative to the location and history at that moment (see
-- 'Graph.Command.expandDirectives').
module Models.Command where

import Models.NID (NID)
import Models.Path.ParsedPath
import MyPrelude

data Command
  = -- | cd
    ChangeNode ParsedPath
  | -- | d
    Dualize
  | -- | mk [--max-repairs N]
    Make MaxRepairs ParsedPath
  | -- | mg [--yes] [--keep] p1 [--keep] p2 …: merge every node the arguments
    -- reach into one; at most one argument is marked @--keep@ (see
    -- 'MergeArgument')
    Merge LargeMerge (NonEmpty MergeArgument)
  | -- | t, tag [--max-repairs N]
    Tag MaxRepairs ParsedPath ParsedPath
  | Text TypedLabel Text
  | -- | desc
    Describe Text
  | -- | rm [--dry-run]
    Remove RemoveMode ParsedPath
  | -- | rmnf [--dry-run]
    RemoveNode RemoveMode ParsedPath
  | -- | at
    At ParsedPath Command
  | -- | dd
    Dedup Text
  | -- | nid
    NodeId
  | -- | :d
    Debug
  | -- | cat [^v]: print the current node's data
    Cat (Maybe VersionName)
  | -- | si [^v]
    ShowImage (Maybe VersionName)
  | -- | :i
    Import FilePath
  | -- | gc [--tagged]: list the nodes that the origin doesn't lead to
    ListUnreached TaggedNodes
  | -- | check-types: list the files with types that their data contradicts
    CheckTypes
  | -- | fsck
    Check
  | -- | fix [--dry-run] [@nid…]: repair the damage that fsck lists, or only
    -- the damage that involves the given nodes
    Fix FixMode FixScope
  | -- | mv
    Move ParsedPath ParsedPath
  | -- | rn [--all-parents]
    Rename DestinationParents ParsedPath ParsedPath
  | -- | cp: copy the selected edge into a destination node
    Copy ParsedPath ParsedPath
  | -- | cl, clone, alias [--all-parents]: relabel without deleting the
    -- selected edge
    Alias DestinationParents ParsedPath ParsedPath
  | -- | vi [^v]
    Edit (Maybe VersionName)
  | -- | split [^v]: give each other version of the current node's data a node of
    -- its own, or copy the node
    Split (Maybe VersionName)
  | -- | sd, set-data: set the current node's data
    SetData DataSource
  | -- | swd, swap-data: exchange the current node's data with that of the
    -- single node the path reaches
    SwapData ParsedPath
  | -- | back: Go back in history by a certain number of steps. Greater number
    -- than amount of history goes maximum amount backwards. Negative number
    -- attempts to go forward in history if there is any recorded.
    Back Int
  | -- | Execute a list of commands sequentially
    Seq (TwoElemList Command)
  | -- | preview, ls [--created] [--modified]
    Preview TimesListed ParsedPath
  | -- | resolve [--mode query|raw]: describe what the path resolves to, for
    -- debugging
    Resolve ResolveMode ParsedPath
  deriving (Eq, Show, Ord, Generic)

-- | The option @--max-repairs N@ of @mk@ and @tag@, if it was given: how
-- many walks the command may make of its path. Without it the limit is
-- 'Models.PathPattern.Residuate.defaultMaxRepairs'.
type MaxRepairs = Maybe RepairsLimit

-- | What @set-data@ sets the current node's data to
data DataSource
  = -- | @set-data p@: the data of the single node that the path reaches,
    -- which must have data
    DataOfNode ParsedPath
  | -- | @set-data ^3fa2c1@ or @set-data ^deleted@: that version of it
    VersionOfData VersionName
  deriving (Eq, Show, Ord, Generic)

-- | Whether @mg@ asks before it merges nodes with very many edges, or was told
-- not to (@--yes@). Only a SQLite graph asks.
data LargeMerge = AskIfLarge | DontAsk
  deriving (Eq, Show, Ord, Generic)

-- | Which times of a node @ls@ shows: when it was last changed (also with
-- @--modified@), when it was created (@--created@), or both (with both options)
data TimesListed = ModificationTime | CreationTime | BothTimes
  deriving (Eq, Show, Ord, Generic)

-- | Whether @gc@ also lists the nodes that a tag leads to (@--tagged@)
data TaggedNodes = LeaveOutTagged | ListTagged
  deriving (Eq, Show, Ord, Generic)

-- | A version of the current node's data, as the user names it
data VersionName
  = -- | @^deleted@: no data
    DeletedVersion
  | -- | @^3fa2c1@: the data whose hash begins with these hex digits
    VersionPrefix Text
  deriving (Eq, Show, Ord, Generic)

-- | An argument of @mg@: a path that must reach at least one node; every
-- node it reaches is merged. A 'Kept' path must reach a single node, whose
-- data the merged node has. In a graph of node files, that node also keeps its
-- id.
data MergeArgument
  = Merged ParsedPath
  | Kept ParsedPath
  deriving (Eq, Show, Ord, Generic)

mergeArgumentPath :: MergeArgument -> ParsedPath
mergeArgumentPath = \case
  Merged p -> p
  Kept p -> p

isKept :: MergeArgument -> Bool
isKept = \case
  Kept _ -> True
  Merged _ -> False

-- | How many parents a @rn@/@cl@ destination may create the edge under: the
-- prefix before its final label must resolve to one node unless the command
-- was given @--all-parents@.
data DestinationParents
  = OneParent
  | AllParents
  deriving (Eq, Show, Ord, Generic)

-- | Whether @fix@ makes its repairs or only lists them (@fix --dry-run@)
data FixMode
  = ApplyRepairs
  | ListRepairs
  deriving (Eq, Show, Ord, Generic)

-- | Which damage @fix@ repairs: all of it, or the damage that involves one
-- of the given nodes (@fix \@nid…@), as 'Models.Damage.damagedNodes' has it
-- (see 'Graph.Fix.inScope')
data FixScope
  = AllDamage
  | DamageOf (Set NID)
  deriving (Eq, Show, Ord, Generic)

-- | How @resolve@ resolves its path: as every query does, with @/\@@ after
-- it to join its outputs (@--mode query@, the default), or as it is written
-- (@--mode raw@)
data ResolveMode
  = ResolveAsQuery
  | ResolveRaw
  deriving (Eq, Show, Ord, Generic)

-- | Whether @rm@/@rmnf@ delete what their path selects or only list what
-- they would delete (@--dry-run@)
data RemoveMode
  = DeleteSelected
  | ListDeletions
  deriving (Eq, Show, Ord, Generic)

-- | Whether a command needs the graph opened: its origin and system nodes
-- there. @fsck@ and @fix@ don't, so that they can run on a graph that is too
-- damaged for that. A sequence doesn't either: each of its commands is asked
-- when it runs, so that @fix ; ls@ repairs the graph and then lists it.
needsOpenGraph :: Command -> Bool
needsOpenGraph = \case
  Check -> False
  Fix _ _ -> False
  Seq _ -> False
  _ -> True
