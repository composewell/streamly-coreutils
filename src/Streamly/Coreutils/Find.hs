{-# LANGUAGE CPP #-}
-- |
-- Module      : Streamly.Coreutils.Find
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- Walk a directory tree, like GNU @find@. In find terminology, the @root@ of
-- the tree or the starting point is the path given to a find function. The
-- term @root@ in this context does not mean the file system root. The output
-- of find is the root followed by every entry under it, each prefixed with the
-- root. The comments in the example below show the equivalent GNU find
-- command.
--
-- Usage:
--
-- >> find id dir                           -- find dir
-- >> find (maxDepth 1) dir                 -- find dir -maxdepth 1
-- >> find (minDepth 1 . maxDepth 1) dir    -- find dir -mindepth 1 -maxdepth 1
-- >> find (followSymlinks True) dir        -- find -L dir
-- >> find (followRootSymlink True) dir     -- find -H dir
-- >> find (parallel id) dir               -- unordered, concurrent traversal
-- >> find levelOrder dir                   -- breadth first, level by level
--
-- Distinguish files and directories:
--
-- >> findEither id dir                     -- directories Left, files Right
-- >> findEitherChunked id dir              -- findEither, in chunks
--
-- Several roots (starting points), like GNU @find a b@, which lists all of
-- @a@ and then all of @b@:
--
-- >> Stream.concatMap (find f) (Stream.fromList [a, b])
-- >> Stream.parConcatMap id (find f) roots     -- roots read concurrently
-- >> Stream.take n (Stream.concatMap (find f) roots)  -- n paths in total
--
-- An empty stream of roots gives an empty output. 'maxResults' and the
-- workers of 'parallel' apply to each root separately. With the chunked
-- functions 'Stream.take' counts chunks, not paths. Unlike GNU @find@, a
-- root that does not exist ends the stream with an exception and the roots
-- after it are not listed; GNU @find@ reports it and lists the other roots.
--
-- Symbolic links are emitted in the output but not followed by default: a
-- symlink to a directory is reported as an entry and its target is not
-- traversed, like the GNU find default (@find -P@). Use 'followSymlinks' to
-- follow them.
--
-- Caveats, compared to GNU @find@: A directory that cannot be read, e.g. for
-- lack of permission, ends the stream with an exception. GNU @find@ reports it
-- and continues.
--
-- The @hfd@ executable in this package is a command line driver for
-- 'findByteChunked'. To compare its speed with GNU @find@ and Rust @fd@:
--
-- @
-- time find > \/dev\/null    # GNU find
-- time fd -u > \/dev\/null   # Rust fd
-- time hfd > \/dev\/null     # this module
-- @

module Streamly.Coreutils.Find
    (
      find
    , findEither
    , findEitherChunked
    , findChunked
#if !defined(CABAL_OS_WINDOWS)
    , findByteChunked
#endif

    -- * Options
    , FindOptions

    -- ** Traversal order
    , depthFirst
    , levelOrder
    , wideDepthFirst

    -- ** Traversal axes
    , Traversal (..)
    , traversal
    , groupByDirectory
    , descendLastChildFirst

    -- ** Concurrency
    , ParallelOptions
    , parallel
    , serial
    , ordered

    -- ** Symbolic links
    , followSymlinks
    , followRootSymlink
    , followNonRootSymlinks

    -- ** Limits
    , minDepth
    , maxDepth
    , maxResults
    )
where

import Data.Bifunctor (bimap)
import Data.List (intercalate)
import Data.Maybe
    ( fromMaybe
#if !defined(CABAL_OS_WINDOWS)
    , isJust
#endif
    )
import Foreign.C.Error (eNOENT)
import GHC.IO.Exception (IOErrorType(UnsupportedOperation))
import Streamly.Data.Stream.Prelude (Stream)
import Streamly.FileSystem.DirIO (ReadOptions)
import Streamly.FileSystem.Path (Path)

import qualified Streamly.Data.Scanl as Scanl
import qualified Streamly.Data.Stream.Prelude as Stream
import qualified Streamly.Data.StreamK as StreamK
#if !defined(CABAL_OS_WINDOWS)
import qualified Streamly.FileSystem.DirIO as DirIO
import qualified Streamly.FileSystem.Path as Path
#endif
import qualified Streamly.Internal.Data.Stream as Stream
    ( bfsConcatIterate
#if MIN_VERSION_streamly_core(0,4,0)
    , bfsConcatIterateRev
    , wideDfsConcatIterate
    , wideDfsConcatIterateRev
#else
    , altBfsConcatIterate
#endif
    , takeEndBy
#if !defined(CABAL_OS_WINDOWS)
    , postscanlMaybe
    , unfoldEachEndBy
#endif
    )
import qualified Streamly.Internal.Data.StreamK as StreamK
    (concatIterateWith)
import qualified Streamly.Internal.FileSystem.DirIO as Dir
    (readEitherChunks, readEitherPaths)
import qualified Streamly.Internal.FileSystem.Path as Path
    (hasTrailingSeparator)

#if !defined(CABAL_OS_WINDOWS)
import Data.Word (Word8)
import Streamly.Data.Array (Array)
import Streamly.Internal.Data.Scanl (Scanl(..), Step(..))

import qualified Streamly.Data.Array as Array
import qualified Streamly.Internal.Data.Array as Array (unsafeSliceOffLen)
import qualified Streamly.Internal.Data.Fold as Fold (Fold, foldtM')
#if MIN_VERSION_streamly_core(0,4,0)
import qualified Streamly.Internal.Syscall.Posix.ReadDir as Dir
    (readEitherByteChunks)
#else
import qualified Streamly.Internal.FileSystem.Posix.ReadDir as Dir
    (readEitherByteChunks)
#endif
#endif

import Streamly.Coreutils.Error (commandError, errnoError)
import Streamly.Coreutils.FileTest (isDir, pathExists, test, testl)

-- = Design notes
--
-- * Timings of listing a sample tree with each traversal, from the
--   streamly-examples ListDir example, in ms, for find, findChunked and
--   findByteChunked. Rust fd (concurrent) took 150 ms.
--
--   > Traversal options                                   find chunk bytes
--   > id                                                   204   164   154
--   > groupByDirectory True . descendLastChildFirst True   264   264   154
--   > traversal BreadthFirst . groupByDirectory True       274   264   154
--   > StreamK interleave (dropped)                         304   194   154
--   > parallel id                                          174   124    94
--   > traversal BreadthFirst . parallel id                 224   134    94
--   > parallel (ordered True)                              234   174   154
--
-- * The default traversal uses (StreamK.concatIterateWith StreamK.append).
--   Stream.concatIterate gives the same order but took 274, 264 and 154 ms; it
--   is kept commented out in iterateWith for benchmarking.
--
-- * The traversal options are based on the axes described in the tree
--   traversal notes in the streamly repository
--   (docs/Developer/tree-traversal.md). The axes are: expansion order
--   (traversal), batching (groupByDirectory), sibling order
--   (descendLastChildFirst) and concurrency (parallel, ordered). Earlier we
--   used a one constructor per traversal scheme, each name combining several
--   choices (WideDepthFirstReverse, DepthFirstParallelOrdered), it was
--   replaced because adding the remaining orders blew up the constructors.
--   Not every combination of axes has a corresponding streamly combinator;
--   iterateWith maps the implemented ones and the others raise an
--   UnsupportedOperation exception when the stream runs.
--
-- * groupByDirectory False is the interleaved batching of the streamly
--   notes for both expansion orders: with BreadthFirst it is the breadth /
--   interleaved order, round robin over the directories that are partly
--   read or not yet read, not a level order. The parallel version is
--   parConcatIterate (interleaved True). The serial version,
--   wideConcatIterate, is not yet in streamly-core master, so the serial
--   traversal raises an UnsupportedOperation exception.
--
-- * Post order (find -depth), the remaining axis, is not exported: no
--   streamly combinator implements it yet.
--
-- * StreamK.mergeIterateWith StreamK.interleave was dropped. It merges the
--   streams pairwise in a balanced tree, so the output is not a useful
--   order, it keeps the partly read directories open and it was the
--   slowest traversal. (traversal BreadthFirst . parallel id) is a better
--   alternative.
--
-- * For the unordered parallel traversals, "depth first" and "breadth
--   first" describe how directories are scheduled, not the output order.
--   The scheduling is set by the work queue of the parConcatIterate
--   channel. The default channel has a LIFO queue (enqueueLIFO in
--   Channel/Append.hs): a worker continues with the directory queued last,
--   which is depth first. With interleaved True the channel has a FIFO
--   queue (enqueueFIFO in Channel/Interleave.hs) and reads the partly read
--   and unread directories round robin, which is breadth first.
--
-- * The serial traversals use the concatIterate combinators, not the unfold
--   ones (unfoldIterateDfs, bfsUnfoldIterate, ...). In streamly-core 0.3 the
--   unfold iterations open each directory as soon as it is emitted, so a
--   breadth first traversal can exceed the open file limit.
--
-- * Each element carries its depth, the root being 0, to implement minDepth
--   and maxDepth. A directory at maxDepth is emitted but not read.
--   readEitherChunks reads only the directories it is given, so all paths in
--   one of its chunks have the same depth.
--
-- * readEitherByteChunks reads the subdirectories it finds in the same call
--   until its buffer is full, so a chunk can contain several depths, and the
--   traversal only schedules the directories it returns unread. With a depth
--   limit, findByteChunked is built from findChunked instead -- which is not
--   efficient, we can fix readEitherByteChunks to support depth cut-off.
--
-- * The chunked readers emit directories only as Left. find and findChunked
--   output the Left elements too, so that directories are listed like GNU
--   find does. The byte chunks of readEitherByteChunks include directories.

-------------------------------------------------------------------------------
-- Options
-------------------------------------------------------------------------------

-- | The order in which a directory tree is traversed.
data Traversal =
      DepthFirst
      -- ^ Depth first: all the directories under a directory are read
      -- before the next directory at the same depth. Keeps the
      -- directories on the current path open, unless 'groupByDirectory';
      -- a very deep tree can exceed the open file limit.
    | BreadthFirst
      -- ^ Breadth first: directories are read in the order they were
      -- found. With 'groupByDirectory', all the directories at one depth
      -- are read before any directory at the next depth, the level order.
      -- Without 'groupByDirectory', the directories that are partly read
      -- or not yet read are read round robin, one entry from each in turn,
      -- which is not a level order; for the example tree in 'FindOptions'
      -- this gives 1, 2, 3, 4, 6, 5, 8, 7, 9. Keeps every partly read
      -- directory open; a very wide tree can exceed the open file limit.
      -- Without 'groupByDirectory', implemented only with 'parallel'.

-- | Options for a parallel traversal, set with 'parallel'.
newtype ParallelOptions = ParallelOptions
    { parallelOrdered :: Bool
    }

defaultParallelOptions :: ParallelOptions
defaultParallelOptions = ParallelOptions {parallelOrdered = False}

-- | Options for the find functions. Modify the defaults with the modifier
-- functions. When two modifiers set the same option, the one applied last,
-- the leftmost in a composition with @(.)@, takes effect.
--
-- The traversal options choose the order in which the tree is visited. The
-- presets 'depthFirst', 'levelOrder' and 'wideDepthFirst' give the common
-- orders. Each preset sets all of 'traversal', 'groupByDirectory' and
-- 'descendLastChildFirst'; these, together with 'parallel' and 'ordered', can
-- also be set individually. A directory is listed before its contents in every
-- order. Each traversal option documents its output order for the
-- following example tree, with the entries of each directory returned by
-- the operating system in the order shown:
--
-- > 1
-- > |-- 2
-- > |   |-- 4
-- > |   |   `-- 8
-- > |   `-- 5
-- > `-- 3
-- >     |-- 6
-- >     |   `-- 9
-- >     `-- 7
--
-- A combination of the traversal options that is not implemented gives a
-- stream that raises an exception ('GHC.IO.Exception.UnsupportedOperation')
-- when it runs.
data FindOptions = FindOptions
    { findTraversal :: Traversal
    , findGroupByDirectory :: Bool
    , findDescendLastChildFirst :: Bool
    , findParallel :: Maybe ParallelOptions
    , findFollowRootSymlink :: Bool
    , findFollowNonRootSymlinks :: Bool
    , findMinDepth :: Int
    , findMaxDepth :: Maybe Int
    , findMaxResults :: Maybe Int
    }

defaultOptions :: FindOptions
defaultOptions =
    FindOptions
        { findTraversal = DepthFirst
        , findGroupByDirectory = False
        , findDescendLastChildFirst = False
        , findParallel = Nothing
        , findFollowRootSymlink = False
        , findFollowNonRootSymlinks = False
        , findMinDepth = 0
        , findMaxDepth = Nothing
        , findMaxResults = Nothing
        }

-- | Traverse the directory tree depth first or breadth first. For the
-- example tree in 'FindOptions':
--
-- * @traversal DepthFirst@: 1, 2, 4, 8, 5, 3, 6, 9, 7
-- * @traversal BreadthFirst . groupByDirectory True@:
--   1, 2, 3, 4, 5, 6, 7, 8, 9
--
-- Default (without this modifier): 'DepthFirst', the order of GNU @find@.
traversal :: Traversal -> FindOptions -> FindOptions
traversal t cfg = cfg {findTraversal = t}

-- | Read each directory from start to end before the reader moves on to
-- another directory.
--
-- In a serial traversal only one directory is open at a time, and the
-- entries of each directory are output together. The paths of the
-- subdirectories found but not yet read are kept in memory. With
-- 'DepthFirst', these are the unread subdirectories of each directory on
-- the path from the root to the directory being read. With 'BreadthFirst',
-- these are the unread directories at the current depth and the
-- subdirectories found so far at the next depth.
--
-- In a 'parallel' traversal each worker has one directory open. Without
-- 'ordered', the entries of directories read by different workers can be
-- interleaved in the output. With 'ordered', the output is the order of the
-- serial traversal. Not implemented with 'parallel'.
--
-- For the example tree in 'FindOptions':
--
-- * @groupByDirectory True@: 1, 2, 3, 4, 5, 8, 6, 7, 9, the order of
--   @ls -R@
-- * @traversal BreadthFirst . groupByDirectory True@:
--   1, 2, 3, 4, 5, 6, 7, 8, 9
--
-- @groupByDirectory True@ with 'DepthFirst' and without
-- 'descendLastChildFirst' needs streamly-core 0.4.
--
-- Default (without this modifier): False, the entries of different
-- directories are interleaved. When a subdirectory is found, reading its
-- parent directory stops. With 'DepthFirst' the subdirectory is read next,
-- and the rest of its parent after it. With 'BreadthFirst' the rest of the
-- parent and then the subdirectory are queued after the directories that
-- are partly read or not yet read, so these directories are read round
-- robin, one entry from each in turn.
groupByDirectory :: Bool -> FindOptions -> FindOptions
groupByDirectory x cfg = cfg {findGroupByDirectory = x}

-- | Descend into the subdirectories of a directory in the reverse of the
-- order they were found. The entries of each directory are still output in
-- the order they were found. Faster than the forward order. For the example
-- tree in 'FindOptions':
--
-- * @groupByDirectory True . descendLastChildFirst True@:
--   1, 2, 3, 6, 7, 9, 4, 5, 8
-- * @traversal BreadthFirst . groupByDirectory True
--   . descendLastChildFirst True@: 1, 2, 3, 6, 7, 4, 5, 8, 9
--
-- Applies only with 'groupByDirectory' and is ignored without it. Without
-- 'groupByDirectory' a subdirectory is read before its later siblings are
-- found, so there is no list of siblings to reverse. With 'BreadthFirst',
-- needs streamly-core 0.4.
--
-- In a 'parallel' traversal without 'ordered', sets the order in which the
-- subdirectories are scheduled, not the output order.
--
-- Default (without this modifier): False, the order they were found.
descendLastChildFirst :: Bool -> FindOptions -> FindOptions
descendLastChildFirst x cfg = cfg {findDescendLastChildFirst = x}

-- A preset sets every axis of the serial order, so that its output does not
-- depend on the options set before it. When an axis is added, each preset
-- sets it to its default, so that the output of a preset does not change.
-- The presets do not set the concurrency options.

-- | Depth first, entries of different directories interleaved, the order
-- of GNU @find@. For the example tree in 'FindOptions':
-- 1, 2, 4, 8, 5, 3, 6, 9, 7.
--
-- Definition:
--
-- >>> :{
-- depthFirst =
--       traversal DepthFirst
--     . groupByDirectory False
--     . descendLastChildFirst False
-- :}
--
-- Use it to reset the traversal order of options received from elsewhere.
-- Works with 'parallel', with and without 'ordered'.
--
-- Default (without this modifier): this order.
depthFirst :: FindOptions -> FindOptions
depthFirst =
      traversal DepthFirst
    . groupByDirectory False
    . descendLastChildFirst False

-- | Breadth first, level by level: every entry at depth @d@ is output before
-- any entry at depth @d + 1@. For the example tree in 'FindOptions':
-- 1, 2, 3, 4, 5, 6, 7, 8, 9.
--
-- Definition:
--
-- >>> :{
-- levelOrder =
--       traversal BreadthFirst
--     . groupByDirectory True
--     . descendLastChildFirst False
-- :}
--
-- @descendLastChildFirst True . levelOrder@ is faster and is still level by
-- level: 1, 2, 3, 6, 7, 4, 5, 8, 9; it needs streamly-core 0.4. Not
-- implemented with 'parallel'.
--
-- Default (without this modifier): 'depthFirst'.
levelOrder :: FindOptions -> FindOptions
levelOrder =
      traversal BreadthFirst
    . groupByDirectory True
    . descendLastChildFirst False

-- | Depth first, the entries of each directory output together, the order
-- of GNU @ls -R@ without sorting. For the example tree in 'FindOptions':
-- 1, 2, 3, 4, 5, 8, 6, 7, 9. Needs streamly-core 0.4.
--
-- Definition:
--
-- >>> :{
-- wideDepthFirst =
--       traversal DepthFirst
--     . groupByDirectory True
--     . descendLastChildFirst False
-- :}
--
-- @descendLastChildFirst True . wideDepthFirst@ is faster: 1, 2, 3, 6, 7, 9,
-- 4, 5, 8. Not implemented with 'parallel'.
--
-- Default (without this modifier): 'depthFirst'.
wideDepthFirst :: FindOptions -> FindOptions
wideDepthFirst =
      traversal DepthFirst
    . groupByDirectory True
    . descendLastChildFirst False

-- | Read directories concurrently. Entries are output as soon as they are
-- read, so the output order is not deterministic, unless 'ordered'. With
-- 'DepthFirst' each worker continues with the directory it found last. With
-- 'BreadthFirst' the directories found so far are read in turn, so one large
-- subtree does not delay the others. Not implemented with
-- 'groupByDirectory'.
--
-- @f@ modifies the current parallel options, or the defaults if the
-- traversal is serial, so @parallel f . parallel g@ is the same as
-- @parallel (f . g)@. To start from the defaults, apply 'serial' first:
-- @parallel f . serial@. Pass 'id' for the default parallel options; each
-- parallel option documents its own default.
--
-- Default (without this modifier): one directory is read at a time.
parallel ::
    (ParallelOptions -> ParallelOptions) -> FindOptions -> FindOptions
parallel f cfg =
    cfg
        { findParallel =
            Just (f (fromMaybe defaultParallelOptions (findParallel cfg)))
        }

-- | Read one directory at a time. Undoes 'parallel' and discards its
-- options.
--
-- Default (without this modifier): one directory is read at a time.
serial :: FindOptions -> FindOptions
serial cfg = cfg {findParallel = Nothing}

-- | Output the entries in the order of the serial traversal. Implemented
-- for 'DepthFirst' only. For the example tree in 'FindOptions':
--
-- * @parallel (ordered True)@: 1, 2, 4, 8, 5, 3, 6, 9, 7
--
-- Default (without this modifier): False, the entries are output in the
-- order they are read.
ordered :: Bool -> ParallelOptions -> ParallelOptions
ordered x cfg = cfg {parallelOrdered = x}

-- | Descend into the root (starting point) if it is a symbolic link to a
-- directory, like @find -H@. Does not change whether the symbolic links
-- under the root are followed, see 'followNonRootSymlinks'.
--
-- Default (without this modifier): a symbolic link given as the root is
-- listed by itself, like @find -P@.
followRootSymlink :: Bool -> FindOptions -> FindOptions
followRootSymlink x cfg = cfg {findFollowRootSymlink = x}

-- | Descend into the directories reached through the symbolic links under
-- the root (starting point). Does not change whether a symbolic link given
-- as the root is followed, see 'followRootSymlink'. GNU @find@ has no option
-- for this alone; @find -L@ follows the root too.
--
-- If the root is a symbolic link and is not followed, it is listed by
-- itself and nothing under it is read, so this option has no effect.
--
-- There is no loop detection: through a symbolic link to an ancestor
-- directory the traversal lists the same entries again at each level, about
-- 40 levels deep, until resolving the path exceeds the system limit on
-- symbolic links (ELOOP). GNU @find -L@ reports a symbolic link to an
-- ancestor directory as a loop and does not descend into it.
--
-- Broken symbolic links, symbolic link loops and symbolic links whose target
-- cannot be accessed are left out of the output. This differs from GNU
-- @find -L@, which:
--
-- * lists a broken symbolic link, without an error;
-- * lists a symbolic link to an inaccessible target and reports an error;
-- * reports an error for a symbolic link loop and does not list it.
--
-- Has no effect on Windows.
--
-- Default (without this modifier): symbolic links under the root are
-- listed but not followed, like @find -P@.
followNonRootSymlinks :: Bool -> FindOptions -> FindOptions
followNonRootSymlinks x cfg = cfg {findFollowNonRootSymlinks = x}

-- | Descend into directories reached through symbolic links, the root
-- (starting point) included, like @find -L@. @followSymlinks False@ follows
-- none, like @find -P@. The caveats of 'followNonRootSymlinks' apply.
--
-- Definition:
--
-- >>> followSymlinks x = followRootSymlink x . followNonRootSymlinks x
--
-- Default (without this modifier): symbolic links are listed but not
-- followed, like @find -P@.
followSymlinks :: Bool -> FindOptions -> FindOptions
followSymlinks x = followRootSymlink x . followNonRootSymlinks x

-- maxBound is stored as no limit, so that it is the same as the default; with
-- a depth limit findByteChunked takes a slower path.

-- | A limit of @n@, 'Nothing' for 'maxBound'. A negative @n@ is 0.
limit :: Int -> Maybe Int
limit n
    | n == maxBound = Nothing
    | otherwise = Just (max 0 n)

-- | Do not output entries at depths less than @n@, like @find -mindepth n@.
-- The root (starting point) is at depth 0 and the entries in it at depth 1.
-- Directories at smaller depths are still read.
--
-- A negative @n@ is treated as 0, as 'take' treats a negative count. GNU
-- @find@ reports an error for a negative @-mindepth@.
--
-- If @n@ is greater than the 'maxDepth', the output is empty and no
-- directory is read. An exception is still raised if the root does not
-- exist. GNU @find@ reads the directories down to the @-maxdepth@.
--
-- Default (without this modifier): 0, the root is listed.
minDepth :: Int -> FindOptions -> FindOptions
minDepth n cfg = cfg {findMinDepth = max 0 n}

-- | Do not descend more than depth @n@, like @find -maxdepth n@. The root
-- (starting point) is at depth 0, so @maxDepth 0@ lists only the root and
-- @maxDepth 1@ lists the root and its entries. @maxDepth maxBound@ sets no
-- limit, the default, e.g. to undo a 'maxDepth' applied earlier.
--
-- A negative @n@ is treated as 0, as 'take' treats a negative count. GNU
-- @find@ reports an error for a negative @-maxdepth@.
--
-- Default (without this modifier): no limit.
maxDepth :: Int -> FindOptions -> FindOptions
maxDepth n cfg = cfg {findMaxDepth = limit n}

-- | Stop after @n@ paths have been output. @maxResults maxBound@ sets no
-- limit, the default, e.g. to undo a 'maxResults' applied earlier. A
-- negative @n@ is treated as 0, as 'take' treats a negative count.
--
-- Default (without this modifier): no limit.
maxResults :: Int -> FindOptions -> FindOptions
maxResults n cfg = cfg {findMaxResults = limit n}

-------------------------------------------------------------------------------
-- Traversal
-------------------------------------------------------------------------------

-- The ignore options apply only to the stat of an entry, done to classify a
-- symlink when following symlinks, or an entry of unknown type. GNU find
-- reports these errors and continues, so we ignore them rather than end the
-- stream. They do not apply to opening a directory. The options have no
-- effect on Windows, and streamly-core 0.3 does not export them there.
{-# INLINE readOptions #-}
readOptions :: FindOptions -> ReadOptions -> ReadOptions
#if defined(CABAL_OS_WINDOWS)
readOptions _ = id
#else
readOptions opts =
      DirIO.followSymlinks (findFollowNonRootSymlinks opts)
    . DirIO.ignoreSymlinkLoops True
    . DirIO.ignoreMissing True
    . DirIO.ignoreInaccessible True
#endif

-- | Whether the traversal is grouped by directory, and whether its descent
-- is reversed. descendLastChildFirst is ignored without groupByDirectory.
batching :: FindOptions -> (Bool, Bool)
batching opts =
    ( findGroupByDirectory opts
    , findGroupByDirectory opts && findDescendLastChildFirst opts
    )

-- | The traversal options as text, for error messages.
traversalName :: FindOptions -> String
traversalName opts =
    intercalate ", "
        [ case findTraversal opts of
            DepthFirst -> "DepthFirst"
            BreadthFirst -> "BreadthFirst"
        , case batching opts of
            (False, _) -> "interleaved"
            (True, False) -> "grouped by directory"
            (True, True) -> "grouped by directory, last child first"
        , case findParallel opts of
            Nothing -> "serial"
            Just p ->
                if parallelOrdered p
                then "parallel ordered"
                else "parallel unordered"
        ]

-- | Expand a tree from the given roots using @next@ to produce the children
-- of an element, 'Nothing' for a leaf. A combination of the traversal
-- options with no implementation gives a stream that raises an exception.
{-# INLINE iterateWith #-}
iterateWith ::
       FindOptions
    -> (a -> Maybe (Stream IO a))
    -> Stream IO a
    -> Stream IO a
iterateWith opts next =
    case findParallel opts of
        Just p ->
            case (findTraversal opts, batching opts, parallelOrdered p) of
                (DepthFirst, (False, False), False) ->
                    Stream.parConcatIterate id parNext
                (BreadthFirst, (False, False), False) ->
                    Stream.parConcatIterate (Stream.interleaved True) parNext
                (DepthFirst, (False, False), True) ->
                    Stream.parConcatIterate (Stream.ordered True) parNext
                _ -> unsupported
        Nothing ->
            case (findTraversal opts, batching opts) of
                -- Slower than the StreamK append, see the design notes.
                -- (DepthFirst, (False, False)) -> Stream.concatIterate next
                (DepthFirst, (False, False)) ->
                    viaK (StreamK.concatIterateWith StreamK.append)
#if MIN_VERSION_streamly_core(0,4,0)
                (DepthFirst, (True, False)) -> Stream.wideDfsConcatIterate next
                (DepthFirst, (True, True)) ->
                    Stream.wideDfsConcatIterateRev next
                (BreadthFirst, (True, True)) -> Stream.bfsConcatIterateRev next
#else
                (DepthFirst, (True, True)) -> Stream.altBfsConcatIterate next
#endif
                (BreadthFirst, (True, False)) -> Stream.bfsConcatIterate next
                _ -> unsupported

    where

    unsupported _ =
        Stream.fromEffect
            $ ioError
            $ commandError
                UnsupportedOperation
                "find"
                ("traversal not implemented: " ++ traversalName opts)
                Nothing

    nextK = maybe StreamK.nil StreamK.fromStream . next

    viaK iter = StreamK.toStream . iter nextK . StreamK.fromStream

    -- parConcatIterate takes a Maybe function since streamly 0.12.0
#if MIN_VERSION_streamly(0,12,0)
    parNext = next
#else
    parNext = fromMaybe Stream.nil . next
#endif

-- | Whether a directory at depth @d@ is read. With minDepth greater than
-- maxDepth nothing below the root is output, so no directory is read.
{-# INLINE descends #-}
descends :: FindOptions -> Int -> Bool
descends opts d =
    case findMaxDepth opts of
        Nothing -> True
        Just n -> d < n && findMinDepth opts <= n

-- | Is the supplied root path a directory? Raise an ENOENT exception if it
-- does not exist.
isDirRoot :: FindOptions -> Path -> IO Bool
isDirRoot opts root = do
    let testRoot =
            if findFollowRootSymlink opts
            then test
            else testl
    r <- testRoot root isDir
    if r
    then pure True
    else do
        exists <- testl root pathExists
        if exists
        then pure False
        else ioError (errnoError "find" eNOENT root)

-- | Each root as 'Left' if it is a directory, 'Right' otherwise. Raise an
-- ENOENT exception for a root that does not exist.
{-# INLINE rootsEither #-}
rootsEither :: FindOptions -> Stream IO Path -> Stream IO (Either Path Path)
rootsEither opts = Stream.mapM tagRoot

    where

    tagRoot root = do
        isD <- isDirRoot opts root
        pure $ (if isD then Left else Right) root

-- XXX The chunked directory readers always put a separator between the
-- directory and the entry name, giving dir//name for a root dir/, where GNU
-- find gives dir/name. readEitherPaths does not, so a root that ends with a
-- separator is read with readEitherPaths. walk takes separate readers for
-- the roots and for the other directories because of this: below a root,
-- directory paths never end with a separator.

-- | Walk the trees from the @roots@, tagging each element with its depth,
-- then drop the elements above minDepth. A root that is a directory is a
-- 'Left' in @roots@. @readRoot@ reads a root directory and @readDir@ any
-- other directory. The roots have their own reader because the chunked
-- directory readers give dir//name for a root dir/, see the XXX note above.
{-# INLINE walk #-}
walk ::
       FindOptions
    -> (a -> Stream IO (Either a a))
    -> (a -> Stream IO (Either a a))
    -> Stream IO (Either a a)
    -> Stream IO (Either a a)
walk opts readRoot readDir =
      fmap snd
    . Stream.filter ((>= findMinDepth opts) . fst)
    . iterateWith opts next
    . fmap (0 :: Int,)

    where

    next (d, Left dir)
        | descends opts d = Just (fmap (d + 1,) (reader d dir))
    next _ = Nothing

    reader d = if d == 0 then readRoot else readDir

-- | Output at most @n@ elements in total from a stream of chunks, cutting the
-- last chunk.
{-# INLINE takeChunks #-}
takeChunks ::
    Int -> Stream IO (Either [a] [b]) -> Stream IO (Either [a] [b])
takeChunks n
    | n <= 0 = const Stream.nil
    | otherwise =
          fmap snd
        . Stream.takeEndBy ((<= 0) . fst)
        . Stream.postscanl (Scanl.mkScanl step (n, Left []))

    where

    step (r, _) xs =
        (r - either length length xs, bimap (take r) (take r) xs)

-------------------------------------------------------------------------------
-- Find
-------------------------------------------------------------------------------

-- The *In functions take a stream of roots, so that the options apply to the
-- whole output: maxResults counts the paths of all the roots, and a parallel
-- traversal reads the directories of all the roots with one set of workers.
-- They are not exported yet; the single root functions are built on them.

-- | Like 'findEither', for each root in a stream of roots, in order.
{-# INLINE findEitherIn #-}
findEitherIn ::
       (FindOptions -> FindOptions)
    -> Stream IO Path
    -> Stream IO (Either Path Path)
findEitherIn f roots =
      maybe id Stream.take (findMaxResults opts)
    $ walk opts readDir readDir (rootsEither opts roots)

    where

    opts = f defaultOptions

    readDir = Dir.readEitherPaths (readOptions opts)

-- | Like 'find', with directories as 'Left' and all other entries as
-- 'Right'. A symbolic link to a directory is 'Right' unless it is followed
-- ('followSymlinks', 'followRootSymlink', 'followNonRootSymlinks').
--
-- Pass 'id' for defaults; each modifier documents its own default.
--
-- Raises an exception if the root (starting point) does not exist or a
-- directory cannot be read.
findEither ::
    (FindOptions -> FindOptions) -> Path -> Stream IO (Either Path Path)
findEither f = findEitherIn f . Stream.fromPure

-- | List the root (starting point) and every entry under it, like the GNU
-- @find root@. The root is emitted as given and each entry is prefixed by the
-- root.
--
-- To print the paths one per line, like @find root@:
--
-- > Stream.fold (Handle.writeWith 32000 stdout)
-- >     $ Stream.unfoldEachEndBy 10 Array.reader
-- >     $ fmap Path.toArray
-- >     $ find id root
--
-- @unfoldEachEndBy@ is in "Streamly.Internal.Data.Stream". On Windows
-- 'Path.toArray' gives UTF-16LE @Word16@ units; insert
-- @Unicode.encodeUtf8 . Unicode.decodeUtf16le@ (from
-- "Streamly.Unicode.Stream") before the fold to write UTF-8.
--
-- Pass 'id' for defaults; each modifier documents its own default.
--
-- Raises an exception if the root (starting point) does not exist or a
-- directory cannot be read.
find :: (FindOptions -> FindOptions) -> Path -> Stream IO Path
find f = fmap (either id id) . findEither f

-- | Like 'findEitherChunked', for each root in a stream of roots, in order.
{-# INLINE findEitherChunkedIn #-}
findEitherChunkedIn ::
       (FindOptions -> FindOptions)
    -> Stream IO Path
    -> Stream IO (Either [Path] [Path])
findEitherChunkedIn f roots =
      maybe id takeChunks (findMaxResults opts)
    $ walk opts readRoot (Dir.readEitherChunks ro)
    $ fmap (bimap pure pure) (rootsEither opts roots)

    where

    opts = f defaultOptions

    ro = readOptions opts

    -- Each root is in a chunk of its own.
    readRoot [dir]
        | Path.hasTrailingSeparator dir =
            fmap (bimap pure pure) (Dir.readEitherPaths ro dir)
    readRoot dirs = Dir.readEitherChunks ro dirs

-- | Like 'findEither' but output a stream of lists of paths (chunks) rather
-- than a single path, which is faster. A 'Left' chunk holds directories only
-- and a 'Right' chunk all other entries. A symbolic link to a directory is in
-- a 'Right' chunk unless it is followed ('followSymlinks',
-- 'followRootSymlink', 'followNonRootSymlinks'). Chunks are never empty.
--
-- Pass 'id' for defaults; each modifier documents its own default.
--
-- Raises an exception if the root (starting point) does not exist or a
-- directory cannot be read.
findEitherChunked ::
       (FindOptions -> FindOptions)
    -> Path
    -> Stream IO (Either [Path] [Path])
findEitherChunked f = findEitherChunkedIn f . Stream.fromPure

-- | Like 'find' but output a stream of lists of paths (chunks) rather than a
-- single path, which is faster. A chunk holds either directories only or
-- non-directory entries only; 'findEitherChunked' marks directory chunks as
-- 'Left'. Chunks are never empty.
--
-- To print the paths one per line, flatten the chunks first:
--
-- > Stream.fold (Handle.writeWith 32000 stdout)
-- >     $ Stream.unfoldEachEndBy 10 Array.reader
-- >     $ fmap Path.toArray
-- >     $ Stream.unfoldEach Unfold.fromList
-- >     $ findChunked id root
--
-- @unfoldEachEndBy@ is in "Streamly.Internal.Data.Stream". On Windows
-- 'Path.toArray' gives UTF-16LE @Word16@ units; insert
-- @Unicode.encodeUtf8 . Unicode.decodeUtf16le@ (from
-- "Streamly.Unicode.Stream") before the fold to write UTF-8.
--
-- Pass 'id' for defaults; each modifier documents its own default.
--
-- Raises an exception if the root (starting point) does not exist or a
-- directory cannot be read.
findChunked :: (FindOptions -> FindOptions) -> Path -> Stream IO [Path]
findChunked f = fmap (either id id) . findEitherChunked f

#if !defined(CABAL_OS_WINDOWS)
data Counts = Counts !Int !Int

-- | Count newlines; Left is the length of the prefix of an array that holds
-- the last line wanted, Right the number of lines still wanted after it.
{-# INLINE countLines #-}
countLines :: Monad m => Int -> Fold.Fold m Word8 (Either Int Int)
countLines n = Fold.foldtM' step (pure (Partial (Counts n 0))) extract

    where

    step (Counts l c) ch =
        let l1 = if ch == 10 then l - 1 else l
         in pure
                $ if l1 == 0
                  then Done (Left (c + 1))
                  else Partial (Counts l1 (c + 1))

    extract (Counts l _) = pure (Right l)

-- XXX Scanl is an awkward abstraction for the case when we are emitting every
-- element and just need to transform the elements using the state. We need a
-- smapM instead for this case. In the scan we are forced to use a Maybe and
-- then catMaybe unnecessarily to store the elements. Because only in the
-- initial state we do not have an element.

-- | Take the first @n@ newline terminated lines from a stream of byte arrays.
{-# INLINE takeLines #-}
takeLines :: Int -> Stream IO (Array Word8) -> Stream IO (Array Word8)
takeLines n
    | n <= 0 = const Stream.nil
    | otherwise =
        Stream.postscanlMaybe
            (Scanl step (pure (Partial (n, Nothing))) extract extract)

    where

    extract (_, arr) = pure arr

    step (l, _) arr = do
        r <- Stream.fold (countLines l) (Array.read arr)
        pure $ case r of
            Left len -> Done (Just (Array.unsafeSliceOffLen 0 len arr))
            Right l1 -> Partial (l1, Just arr)

-- | Newline terminated paths in one byte array.
toLines :: [Path] -> IO (Array Word8)
toLines =
      Stream.fold Array.create
    . Stream.unfoldEachEndBy 10 Array.reader
    . Stream.fromList
    . fmap Path.toArray

-- readEitherByteChunks reads the subdirectories it finds in the same call
-- until its buffer is full, and returns only the remaining ones as Left for
-- the traversal to schedule. The output order is therefore set by the
-- reader, not by the traversal options, so findByteChunked ignores
-- traversal, groupByDirectory and descendLastChildFirst and always iterates
-- depth first. Otherwise the combinations iterateWith does not implement would
-- raise UnsupportedOperation although they do not affect the order.
-- parallel and ordered are kept: parallel reads directories concurrently,
-- and ordered gives the output order of the serial findByteChunked.
--
-- The Haddock of findByteChunked makes the traversal options hints: no
-- combination raises an exception, and the order is unspecified. A later
-- version that applies them must fall back to an implemented traversal for
-- a combination that iterateWith does not implement, instead of raising
-- UnsupportedOperation. Raising it later would break callers that set the
-- options today.
--
-- With a depth limit findByteChunked is built from findEitherChunkedIn,
-- which can apply the traversal options. They are ignored there too, so
-- that the options have the same effect with and without a depth limit.
--
-- readEitherByteChunks could support the options to a certain extent. With
-- an option to read only the given directories and return every
-- subdirectory as Left, the traversal would schedule every directory, so
-- traversal, groupByDirectory and descendLastChildFirst would apply at the
-- granularity of a chunk.

-- | Like 'findByteChunked', for each root in a stream of roots. The roots
-- are output in order, each followed by the paths under it in an
-- unspecified order.
{-# INLINE findByteChunkedIn #-}
findByteChunkedIn ::
    (FindOptions -> FindOptions) -> Stream IO Path -> Stream IO (Array Word8)
findByteChunkedIn f roots =
    maybe id takeLines (findMaxResults opts)
        $ if findMinDepth opts > 0 || isJust (findMaxDepth opts)
          then
              Stream.mapM (toLines . either id id)
                  (findEitherChunkedIn (const unlimited) roots)
          else Stream.catRights $ iterateWith byteOpts next seed

    where

    opts = f defaultOptions

    -- maxResults is applied by takeLines
    unlimited = byteOpts {findMaxResults = Nothing}

    -- The traversal options are ignored, see the note above.
    byteOpts =
        opts
            { findTraversal = DepthFirst
            , findGroupByDirectory = False
            , findDescendLastChildFirst = False
            }

    ro = readOptions opts

    seed = Stream.concatMapM rootSeed roots

    -- The root as a line, then the seeds for the tree if it is a directory.
    rootSeed root = do
        isD <- isDirRoot opts root
        rootLine <- toLines [root]
        pure
            $ Stream.cons (Right rootLine)
            $ if isD then dirSeed root else Stream.nil

    dirSeed root =
        if Path.hasTrailingSeparator root
        then Stream.concatMapM listRoot (Dir.readEitherPaths ro root)
        else Stream.fromPure (Left [root])

    -- A directory is output as a line and read as a seed.
    listRoot (Left dir) = do
        line <- toLines [dir]
        pure $ Stream.fromList [Right line, Left [dir]]
    listRoot (Right file) = Stream.fromPure . Right <$> toLines [file]

    next = either (Just . Dir.readEitherByteChunks ro) (const Nothing)

-- | Like 'find' but outputs the paths as bytes, each path followed by a
-- newline, in arrays of up to 32 KB. This is the fastest way to list a tree.
-- The bytes of a path are the bytes the operating system returns, without
-- any decoding or encoding. A path is not allowed to contain a newline.
--
-- The root is output first. The order of the other paths is unspecified.
-- 'minDepth' and 'maxDepth' apply; with either of them listing is slower.
--
-- 'traversal', 'groupByDirectory' and 'descendLastChildFirst', and the presets
-- that set them, are hints: no combination of them raises an exception. They
-- are currently ignored. A later version may use them to choose the order
-- where it can; the order stays unspecified.
--
-- The arrays can be written out unchanged:
--
-- > Stream.fold (Handle.writeChunks stdout) $ findByteChunked id root
--
-- Pass 'id' for defaults; each modifier documents its own default.
--
-- Raises an exception if the root (starting point) does not exist or a
-- directory cannot be read. Not available on Windows.
findByteChunked ::
    (FindOptions -> FindOptions) -> Path -> Stream IO (Array Word8)
findByteChunked f = findByteChunkedIn f . Stream.fromPure
#endif
