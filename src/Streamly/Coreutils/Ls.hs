-- |
-- Module      : Streamly.Coreutils.Ls
-- Copyright   : (c) 2022 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- List directory contents.
--
-- Usage:
--
-- >> ls id dir                                    -- ls -A dir
-- >> ls (recursive True) dir                      -- ls -AR dir
-- >> ls (recursive True . levelOrder) dir         -- level by level
--
-- Caveats, compared to GNU @ls@:
--
-- * Entries whose names start with a dot are listed, like @ls -A@. GNU @ls@
--   hides them by default.
-- * Entries are not sorted. Within a directory they are in the order the
--   operating system returns them. GNU @ls@ sorts by name.
-- * With @recursive True@ the output is a single stream that starts with
--   the given directory, not one block per directory with a heading.
--
-- The API and the defaults of this module are likely to change. Dot files
-- may be hidden and entries sorted by name by default, like GNU @ls@.

module Streamly.Coreutils.Ls
    (
      ls

    -- * Options
    , LsOptions
    , recursive

    -- ** Traversal order
    , depthFirst
    , levelOrder
    , wideDepthFirst
    , descendLastChildFirst
    )
where

import Streamly.Data.Stream (Stream)
import Streamly.FileSystem.Path (Path)

import qualified Streamly.Data.Stream as Stream

import Streamly.Coreutils.Error (relocateErrors)
import Streamly.Coreutils.Find
    (FindOptions, findEither, followRootSymlink, maxDepth)

import qualified Streamly.Coreutils.Find as Find

-- = Design notes
--
-- * ls is built on findEither and has no traversal code of its own; see
--   design/find.md. The Ls order modifiers are the Find presets and
--   descendLastChildFirst, with the same names, applied to the Find options.
--   Ls does not export the other Find traversal axes, so it offers only the
--   orders that suit a listing. Its default order differs from that of Find:
--   descendLastChildFirst True . wideDepthFirst, like ls -R.
--
-- * The root symlink is followed (find -H), like GNU ls follows a symlink
--   given on the command line. A directory root is the first element of
--   findEither (maxDepth 1); ls drops it. A non-directory root is the only
--   element and is kept, like GNU ls lists a file operand. minDepth 1 would
--   drop a non-directory root as well.
--
-- * Errors that findEither raises itself have the location "find"; ls
--   changes it to "ls", the command name. Errors from the directory readers
--   carry their own location and propagate unchanged.
--
-- * ls is more of a printing to console tool. We can return chunked arrays
--   with newlines and short or long info in this API which are directly
--   printable. In the "find" API we can return Path and structured Stat data
--   instead for programmatic control.
--
-- * We can also have options to follow symlinks and other directory
--   traversal options.

-- | Options for 'ls'. Modify the defaults with the modifier functions.
--
-- The order presets ('depthFirst', 'levelOrder', 'wideDepthFirst') and
-- 'descendLastChildFirst' choose the order of a recursive listing, and have no
-- effect without @recursive True@. They have the same names and give the
-- same orders as the options of "Streamly.Coreutils.Find". Each documents
-- its output order for the following example tree, with the entries of each
-- directory returned by the operating system in the order shown:
--
-- > 1
-- > |-- 2
-- > |   `-- 4
-- > |       `-- 7
-- > `-- 3
-- >     `-- 5
-- >         `-- 6
--
-- Default order (without any of these modifiers):
-- @descendLastChildFirst True . wideDepthFirst@, 1, 2, 3, 5, 6, 4, 7. Like GNU
-- @ls -R@, the entries of a directory are contiguous and so are those of a
-- subtree; GNU @ls -R@ descends in sorted order.
data LsOptions = LsOptions
    { lsRecursive :: Bool
    , lsOrder :: FindOptions -> FindOptions
    }

-- XXX Use wideDepthFirst, which descends in the order listed, like ls -R,
-- once streamly-core 0.4 is the minimum version.
defaultOptions :: LsOptions
defaultOptions = LsOptions
    { lsRecursive = False
    , lsOrder = Find.descendLastChildFirst True . Find.wideDepthFirst
    }

-- | List the subdirectories recursively, like @ls -R@.
--
-- Default (without this modifier): only the given directory is listed.
recursive :: Bool -> LsOptions -> LsOptions
recursive opt cfg = cfg {lsRecursive = opt}

-- The order modifiers compose the Find modifiers in the order the Ls
-- modifiers are applied, so the one applied last takes effect, as in Find.

-- | Add Find order modifiers to the options.
order :: (FindOptions -> FindOptions) -> LsOptions -> LsOptions
order f cfg = cfg {lsOrder = f . lsOrder cfg}

-- | Pre-order depth first, the order of GNU @find@: descend into a
-- subdirectory as soon as it is listed. Keeps the directories on the
-- current path open; a very deep tree can exceed the open file limit. For
-- the example tree in 'LsOptions': 1, 2, 4, 7, 3, 5, 6.
--
-- Default (without this modifier):
-- @descendLastChildFirst True . wideDepthFirst@.
depthFirst :: LsOptions -> LsOptions
depthFirst = order Find.depthFirst

-- | Level by level: all entries at depth one, then all at depth two, and so
-- on. Holds the directories of the next level in memory, which can be large
-- for a wide tree. For the example tree in 'LsOptions': 1, 2, 3, 4, 5, 7,
-- 6.
--
-- Default (without this modifier):
-- @descendLastChildFirst True . wideDepthFirst@.
levelOrder :: LsOptions -> LsOptions
levelOrder = order Find.levelOrder

-- | List all entries of a directory, then list each of its subdirectories
-- in turn, recursively, in the order they were listed. Holds the
-- subdirectories not yet listed along the current path in memory. For the
-- example tree in 'LsOptions': 1, 2, 3, 4, 7, 5, 6. Needs streamly-core
-- 0.4.
--
-- Default (without this modifier):
-- @descendLastChildFirst True . wideDepthFirst@.
wideDepthFirst :: LsOptions -> LsOptions
wideDepthFirst = order Find.wideDepthFirst

-- | Descend into the subdirectories of a directory in the reverse of the
-- order they were listed. The entries of each directory are still output in
-- the order they were listed. Applies to 'levelOrder' and 'wideDepthFirst',
-- and is ignored with 'depthFirst'. For the example tree in 'LsOptions':
--
-- * @descendLastChildFirst True . wideDepthFirst@: 1, 2, 3, 5, 6, 4, 7
-- * @descendLastChildFirst True . levelOrder@: 1, 2, 3, 5, 4, 7, 6; needs
--   streamly-core 0.4
--
-- Default (without this modifier): True with the default order. Each order
-- preset sets it to False.
descendLastChildFirst :: Bool -> LsOptions -> LsOptions
descendLastChildFirst x = order (Find.descendLastChildFirst x)

-- | Drop the first element of a stream if it is a 'Left'.
dropLeftHead :: Monad m => Stream m (Either a b) -> Stream m (Either a b)
dropLeftHead s =
    Stream.concatEffect $ do
        r <- Stream.uncons s
        pure $ case r of
            Nothing -> Stream.nil
            Just (Left _, rest) -> rest
            Just (x, rest) -> Stream.cons x rest

-- | List the entries of a directory, like @ls -A@. Directories are 'Left'
-- and other entries, including symlinks to directories, are 'Right'. Each
-- entry is prefixed with the given directory path. @.@ and @..@ are not
-- listed. A path that is not a directory is listed by itself, as 'Right',
-- like @ls file@. A symlink to a directory given as the path is followed,
-- like @ls link@.
--
-- With @recursive True@ the output starts with the given directory itself,
-- as 'Left', followed by the entries of the whole tree. Symlinks under the
-- given directory are not followed.
--
-- Pass 'id' for the defaults; each modifier documents its own default.
--
-- Raises an exception if the path does not exist or a directory cannot be
-- read.
ls :: (LsOptions -> LsOptions) -> Path -> Stream IO (Either Path Path)
ls f dir = relocateErrors "find" "ls" entries

    where

    opts = f defaultOptions
    follow = followRootSymlink True

    entries
        | lsRecursive opts = findEither (follow . lsOrder opts) dir
        | otherwise = dropLeftHead (findEither (follow . maxDepth 1) dir)
