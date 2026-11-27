{-# LANGUAGE CPP #-}
-- |
--
-- Module      : Streamly.Test.Coreutils.Find
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : Apache-2.0
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- Tests for 'Streamly.Coreutils.Find'. The expected output is that of GNU
-- @find@. The order of the entries within a directory is the order the
-- operating system returns them in, so the traversal tests check the
-- structure of the output, not a fixed list.

module Streamly.Test.Coreutils.Find (main) where

import Control.Monad (forM_)
import Data.Bifunctor (bimap)
import Data.Either (lefts, rights)
import Data.List (isPrefixOf, sort)
import System.Directory
    ( createDirectoryIfMissing
#if !defined(CABAL_OS_WINDOWS)
    , createDirectory
    , createDirectoryLink
    , createFileLink
#endif
    )
import GHC.IO.Exception (IOErrorType(UnsupportedOperation), IOException(..))
import System.FilePath (splitDirectories, (</>))
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec hiding (parallel)

#if !defined(CABAL_OS_WINDOWS)
import Data.Char (chr)
#endif

import Streamly.Coreutils.Find
    ( FindOptions
    , Traversal(..)
    , depthFirst
    , descendLastChildFirst
    , groupByDirectory
    , find
    , findChunked
    , findEither
    , findEitherChunked
    , levelOrder
    , maxDepth
    , maxResults
    , minDepth
    , ordered
    , parallel
    , serial
    , traversal
    , wideDepthFirst
#if !defined(CABAL_OS_WINDOWS)
    , findByteChunked
    , followNonRootSymlinks
    , followRootSymlink
    , followSymlinks
#endif
    )

import qualified Streamly.Data.Stream as Stream
import qualified Streamly.FileSystem.Path as Path
#if !defined(CABAL_OS_WINDOWS)
import qualified Streamly.Data.Array as Array
#endif

-------------------------------------------------------------------------------
-- Fixture
-------------------------------------------------------------------------------

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = withSystemTempDirectory "find-test-"

-- | Directories of the fixture tree, relative to the root. The root has more
-- subdirectories than the chunked reader puts in one chunk (4).
fixtureDirs :: [FilePath]
fixtureDirs =
    [ "a", "a" </> "a1", "a" </> "a2", "a" </> "a1" </> "deep"
    , "b", "b" </> "b1", "c", "d", "e", "f"
    ]

-- | Files of the fixture tree, relative to the root.
fixtureFiles :: [FilePath]
fixtureFiles =
    [ "f1", "f2", "a" </> "fa", "a" </> "a1" </> "fa1"
    , "a" </> "a1" </> "deep" </> "fdeep", "b" </> "b1" </> "fb1"
    ]

makeFixture :: FilePath -> IO ()
makeFixture root = do
    forM_ fixtureDirs $ \d -> createDirectoryIfMissing True (root </> d)
    forM_ fixtureFiles $ \f -> writeFile (root </> f) ""

-- | All paths of the fixture tree at depths from @lo@ to @hi@, the root
-- being at depth 0.
fixtureAt :: FilePath -> Int -> Int -> [FilePath]
fixtureAt root lo hi =
    sort
        [ root </> p
        | p <- "" : fixtureDirs ++ fixtureFiles
        , let n = if null p then 0 else depth p
        , n >= lo, n <= hi
        ]

-------------------------------------------------------------------------------
-- Running find
-------------------------------------------------------------------------------

type Options = FindOptions -> FindOptions

findS :: Options -> FilePath -> IO [FilePath]
findS f dir = do
    p <- Path.fromString dir
    map Path.toString <$> Stream.toList (find f p)

findEitherS :: Options -> FilePath -> IO [Either FilePath FilePath]
findEitherS f dir = do
    p <- Path.fromString dir
    xs <- Stream.toList (findEither f p)
    pure (map (either (Left . Path.toString) (Right . Path.toString)) xs)

findEitherChunkedS ::
    Options -> FilePath -> IO [Either [FilePath] [FilePath]]
findEitherChunkedS f dir = do
    p <- Path.fromString dir
    xs <- Stream.toList (findEitherChunked f p)
    pure (map (bimap (map Path.toString) (map Path.toString)) xs)

findChunkedS :: Options -> FilePath -> IO [[FilePath]]
findChunkedS f dir = do
    p <- Path.fromString dir
    map (map Path.toString) <$> Stream.toList (findChunked f p)

#if !defined(CABAL_OS_WINDOWS)
findByteChunkedS :: Options -> FilePath -> IO [FilePath]
findByteChunkedS f dir = do
    p <- Path.fromString dir
    arrs <- Stream.toList (findByteChunked f p)
    pure $ lines $ map (chr . fromIntegral) $ concatMap Array.toList arrs
#endif

-- | The output of every find function, as a flat list of paths.
variants :: [(String, Options -> FilePath -> IO [FilePath])]
variants =
    [ ("find", findS)
    , ("findEither", \f d -> map (either id id) <$> findEitherS f d)
    , ( "findEitherChunked"
      , \f d -> concatMap (either id id) <$> findEitherChunkedS f d
      )
    , ("findChunked", \f d -> concat <$> findChunkedS f d)
#if !defined(CABAL_OS_WINDOWS)
    , ("findByteChunked", findByteChunkedS)
#endif
    ]

-------------------------------------------------------------------------------
-- Structure of the output
-------------------------------------------------------------------------------

depth :: FilePath -> Int
depth = length . splitDirectories

-- | A proper descendant of a directory.
isUnder :: FilePath -> FilePath -> Bool
isUnder d p =
    let ds = splitDirectories d
        ps = splitDirectories p
     in ds `isPrefixOf` ps && length ps > length ds

isChildOf :: FilePath -> FilePath -> Bool
isChildOf d p = isUnder d p && depth p == depth d + 1

-- | All elements that satisfy the predicate are at the head of the list.
prefix :: (a -> Bool) -> [a] -> Bool
prefix p = not . any p . dropWhile p

-- | All elements that satisfy the predicate are adjacent in the list.
contiguous :: (a -> Bool) -> [a] -> Bool
contiguous p = prefix p . dropWhile (not . p)

-- | Each directory in the list with the paths that follow it.
withRest :: [Either FilePath FilePath] -> [(FilePath, [FilePath])]
withRest xs =
    [ (d, map (either id id) rest)
    | (Left d, rest) <- zip xs (drop 1 (scanr (:) [] xs))
    ]

isDfs :: [Either FilePath FilePath] -> Bool
isDfs xs = and [prefix (isUnder d) rest | (d, rest) <- withRest xs]

isWideDfs :: [Either FilePath FilePath] -> Bool
isWideDfs xs =
    and
        [ contiguous (isUnder d) rest
            && prefix (isChildOf d) (filter (isUnder d) rest)
        | (d, rest) <- withRest xs
        ]

isBfs :: [Either FilePath FilePath] -> Bool
isBfs xs =
    let ds = map (depth . either id id) xs
     in and (zipWith (<=) ds (drop 1 ds))

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

-- | The order guarantee of each traversal, if any.
type Order = [Either FilePath FilePath] -> Bool

traversals :: [(Options, String, Maybe Order)]
traversals =
    [ (id, "id", Just isDfs)
#if MIN_VERSION_streamly_core(0,4,0)
    , (groupByDirectory True, "groupByDirectory True", Just isWideDfs)
    , ( serial . groupByDirectory True . parallel id
      , "serial . groupByDirectory True . parallel id"
      , Just isWideDfs
      )
#endif
    , ( groupByDirectory True . descendLastChildFirst True
      , "groupByDirectory True . descendLastChildFirst True"
      , Just isWideDfs
      )
    , ( descendLastChildFirst True . groupByDirectory True
      , "descendLastChildFirst True . groupByDirectory True"
      , Just isWideDfs
      )
    , (descendLastChildFirst True, "descendLastChildFirst True", Just isDfs)
    , ( groupByDirectory False . descendLastChildFirst True
      , "groupByDirectory False . descendLastChildFirst True"
      , Just isDfs
      )
    , ( parallel id . descendLastChildFirst True
      , "parallel id . descendLastChildFirst True"
      , Nothing
      )
    , ( traversal BreadthFirst . groupByDirectory True
      , "traversal BreadthFirst . groupByDirectory True"
      , Just isBfs
      )
#if MIN_VERSION_streamly_core(0,4,0)
    , ( traversal BreadthFirst
            . groupByDirectory True
            . descendLastChildFirst True
      , "traversal BreadthFirst . groupByDirectory True"
            ++ " . descendLastChildFirst True"
      , Just isBfs
      )
#endif
    , (parallel id, "parallel id", Nothing)
    , ( traversal BreadthFirst . parallel id
      , "traversal BreadthFirst . parallel id"
      , Nothing
      )
    , (parallel (ordered True), "parallel (ordered True)", Just isDfs)
    , ( parallel id . parallel (ordered True)
      , "parallel id . parallel (ordered True)"
      , Just isDfs
      )
    , ( traversal BreadthFirst
          . parallel (ordered False) . parallel (ordered True)
      , "traversal BreadthFirst"
          ++ " . parallel (ordered False) . parallel (ordered True)"
      , Nothing
      )
    , ( traversal BreadthFirst
          . parallel id . serial . parallel (ordered True)
      , "traversal BreadthFirst"
          ++ " . parallel id . serial . parallel (ordered True)"
      , Nothing
      )
    , ( traversal BreadthFirst . groupByDirectory True
          . serial . parallel id
      , "traversal BreadthFirst . groupByDirectory True"
          ++ " . serial . parallel id"
      , Just isBfs
      )
    -- The presets set every axis of the serial order, so the options
    -- applied before a preset do not change its order.
    , ( depthFirst . traversal BreadthFirst . groupByDirectory True
          . descendLastChildFirst True
      , "depthFirst . traversal BreadthFirst . groupByDirectory True"
          ++ " . descendLastChildFirst True"
      , Just isDfs
      )
    , ( parallel (ordered True) . depthFirst
      , "parallel (ordered True) . depthFirst"
      , Just isDfs
      )
    , (levelOrder, "levelOrder", Just isBfs)
    , ( levelOrder . groupByDirectory False . descendLastChildFirst True
      , "levelOrder . groupByDirectory False . descendLastChildFirst True"
      , Just isBfs
      )
    , ( descendLastChildFirst True . wideDepthFirst
      , "descendLastChildFirst True . wideDepthFirst"
      , Just isWideDfs
      )
#if MIN_VERSION_streamly_core(0,4,0)
    , ( descendLastChildFirst True . levelOrder
      , "descendLastChildFirst True . levelOrder"
      , Just isBfs
      )
    , (wideDepthFirst, "wideDepthFirst", Just isWideDfs)
    , ( wideDepthFirst . traversal BreadthFirst . descendLastChildFirst True
      , "wideDepthFirst . traversal BreadthFirst . descendLastChildFirst True"
      , Just isWideDfs
      )
#endif
    ]

traversalSpec :: (Options, String, Maybe Order) -> Spec
traversalSpec (f, name, order) =
    describe ("traversal options " ++ name) $ do
        it "findEither lists the tree, directories as Left" $
            withTempDir $ \root -> do
                makeFixture root
                xs <- findEitherS f root
                sort (lefts xs)
                    `shouldBe` sort (root : map (root </>) fixtureDirs)
                sort (rights xs) `shouldBe` sort (map (root </>) fixtureFiles)

        it "findEitherChunked lists the tree, directories as Left" $
            withTempDir $ \root -> do
                makeFixture root
                xs <- findEitherChunkedS f root
                sort (concat (lefts xs))
                    `shouldBe` sort (root : map (root </>) fixtureDirs)
                sort (concat (rights xs))
                    `shouldBe` sort (map (root </>) fixtureFiles)

        forM_ variants $ \(vname, run) ->
            it (vname ++ " lists every path once") $
                withTempDir $ \root -> do
                    makeFixture root
                    xs <- run f root
                    sort xs `shouldBe` fixtureAt root 0 maxBound

        case order of
            Nothing -> pure ()
            Just ok ->
                it "findEither lists the tree in its order" $
                    withTempDir $ \root -> do
                        makeFixture root
                        xs <- findEitherS f root
                        ok xs `shouldBe` True

-- | Traversal options with no implementation.
unsupported :: [(Options, String)]
unsupported =
    [ (traversal BreadthFirst, "traversal BreadthFirst")
    , ( parallel id . groupByDirectory True . descendLastChildFirst True
      , "parallel id . groupByDirectory True . descendLastChildFirst True"
      )
    , ( parallel id . groupByDirectory True
      , "parallel id . groupByDirectory True"
      )
    , ( traversal BreadthFirst . parallel (ordered True)
      , "traversal BreadthFirst . parallel (ordered True)"
      )
    , ( traversal BreadthFirst . parallel id . parallel (ordered True)
      , "traversal BreadthFirst . parallel id . parallel (ordered True)"
      )
    , (parallel id . levelOrder, "parallel id . levelOrder")
    , (parallel id . wideDepthFirst, "parallel id . wideDepthFirst")
    ]

-- | findByteChunked ignores the traversal options, so it is tested
-- separately.
unsupportedSpec :: Spec
unsupportedSpec =
    forM_ unsupported $ \(f, name) -> do
        forM_ (filter ((/= "findByteChunked") . fst) variants)
            $ \(vname, run) ->
                it (vname ++ " (" ++ name ++ ") " ++ raises) $
                    withTempDir $ \root -> do
                        makeFixture root
                        run f root `shouldThrow` isUnsupported
#if !defined(CABAL_OS_WINDOWS)
        it ("findByteChunked (" ++ name ++ ") lists the tree") $
            withTempDir $ \root -> do
                makeFixture root
                xs <- findByteChunkedS f root
                sort xs `shouldBe` fixtureAt root 0 maxBound
        it ("findByteChunked (maxDepth 2 . " ++ name ++ ") lists the tree") $
            withTempDir $ \root -> do
                makeFixture root
                xs <- findByteChunkedS (maxDepth 2 . f) root
                sort xs `shouldBe` fixtureAt root 0 2
#endif

    where

    raises = "raises UnsupportedOperation"

    isUnsupported e = ioe_type e == UnsupportedOperation

depthSpec :: Spec
depthSpec =
    forM_ variants $ \(vname, run) ->
        describe vname $ do
            let check f lo hi = withTempDir $ \root -> do
                    makeFixture root
                    xs <- run f root
                    sort xs `shouldBe` fixtureAt root lo hi

            it "maxDepth 0 lists the root only" $ check (maxDepth 0) 0 0
            it "maxDepth 1 lists the root and its entries" $
                check (maxDepth 1) 0 1
            it "minDepth 1 . maxDepth 1 lists the entries of the root" $
                check (minDepth 1 . maxDepth 1) 1 1
            it "minDepth 2 lists depths 2 and more" $
                check (minDepth 2) 2 maxBound
            it "minDepth 2 . maxDepth 3 lists depths 2 to 3" $
                check (minDepth 2 . maxDepth 3) 2 3
            it "minDepth 2 . maxDepth 1 lists nothing" $
                check (minDepth 2 . maxDepth 1) 2 1
            it "minDepth 2 . maxDepth 1 fails on a missing root" $
                withTempDir $ \root ->
                    run (minDepth 2 . maxDepth 1) (root </> "missing")
                        `shouldThrow` isDoesNotExistError
            it "negative depths are 0" $
                check (minDepth (-1) . maxDepth (-1)) 0 0
            it "maxDepth maxBound . maxDepth 1 lists every depth" $
                check (maxDepth maxBound . maxDepth 1) 0 maxBound
            it "with parallel id" $
                check (minDepth 1 . maxDepth 2 . parallel id) 1 2

maxResultsSpec :: Spec
maxResultsSpec =
    forM_ variants $ \(vname, run) ->
        describe vname $ do
            it "maxResults 0 lists nothing" $ withTempDir $ \root -> do
                makeFixture root
                run (maxResults 0) root `shouldReturn` []

            it "maxResults n lists the first n paths" $
                withTempDir $ \root -> do
                    makeFixture root
                    xs <- run id root
                    forM_ [1, 3, 7, length xs, length xs + 5] $ \n ->
                        run (maxResults n) root
                            `shouldReturn` take n xs

            it "maxResults maxBound . maxResults 1 lists every path" $
                withTempDir $ \root -> do
                    makeFixture root
                    xs <- run id root
                    run (maxResults maxBound . maxResults 1) root
                        `shouldReturn` xs

            it "with a depth limit" $ withTempDir $ \root -> do
                makeFixture root
                xs <- run (maxResults 4 . minDepth 1) root
                length xs `shouldBe` 4
                all (`elem` fixtureAt root 1 maxBound) xs `shouldBe` True

rootSpec :: Spec
rootSpec =
    forM_ variants $ \(vname, run) ->
        describe vname $ do
            it "lists a file root by itself" $ withTempDir $ \root -> do
                writeFile (root </> "file") ""
                run id (root </> "file") `shouldReturn` [root </> "file"]

            it "lists an empty directory by itself" $ withTempDir $ \root ->
                run id root `shouldReturn` [root]

            it "fails on a missing root" $ withTempDir $ \root ->
                run id (root </> "missing")
                    `shouldThrow` isDoesNotExistError

            -- GNU find appends an entry name to a root that ends with a
            -- separator without adding another separator.
            it "keeps the trailing separator of the root" $
                withTempDir $ \root -> do
                    makeFixture root
                    let r = root ++ "/"
                    xs <- run (maxDepth 1) r
                    sort xs `shouldBe` sort
                        (r : map (r ++) (filter ((== 1) . depth)
                            (fixtureDirs ++ fixtureFiles)))

#if !defined(CABAL_OS_WINDOWS)
            it "does not follow a symlink by default" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    xs <- run id root
                    filter (isUnder (root </> "link")) xs `shouldBe` []
                    (root </> "link") `elem` xs `shouldBe` True

            it "lists a symlink root by itself by default" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    run id (root </> "link") `shouldReturn` [root </> "link"]

            it "follows symlinks with followSymlinks True" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    let a = root </> "a"
                        link = root </> "link"
                        underA = filter (\p -> p == a || isUnder a p)
                                    (fixtureAt root 0 maxBound)
                    xs <- run (followSymlinks True) link
                    sort xs `shouldBe`
                        sort (map ((link ++) . drop (length a)) underA)

            it "does not fail on a symlink loop with followSymlinks True" $
                withTempDir $ \root -> do
                    createFileLink "self" (root </> "self")
                    xs <- run (followSymlinks True) root
                    root `elem` xs `shouldBe` True

            -- Descends through the link until path resolution fails with
            -- ELOOP, which is ignored.
            it "stops at a symlink to an ancestor with followSymlinks True" $
                withTempDir $ \root -> do
                    createDirectory (root </> "d")
                    createDirectoryLink ".." (root </> "d" </> "up")
                    xs <- run (followSymlinks True) root
                    (root </> "d" </> "up") `elem` xs `shouldBe` True

            it "follows only the root with followRootSymlink True" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    createDirectoryLink "a1" (root </> "a" </> "link1")
                    let link = root </> "link"
                    xs <- run (followRootSymlink True . maxDepth 1) link
                    sort xs `shouldBe` sort
                        [ link, link </> "a1", link </> "a2"
                        , link </> "fa", link </> "link1"
                        ]
                    ys <- run (followRootSymlink True) link
                    filter (isUnder (link </> "link1")) ys `shouldBe` []

            it ("follows only below the root with followRootSymlink False"
                ++ " . followSymlinks True") $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    let link = root </> "link"
                        opts = followRootSymlink False . followSymlinks True
                    run opts link `shouldReturn` [link]
                    xs <- run opts root
                    any (isUnder link) xs `shouldBe` True

            it "follows only below the root with followNonRootSymlinks True" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    let link = root </> "link"
                        opts = followNonRootSymlinks True
                    run opts link `shouldReturn` [link]
                    xs <- run opts root
                    any (isUnder link) xs `shouldBe` True

            -- Each axis modifier sets one field, so the order of the two
            -- does not matter.
            it "followRootSymlink and followNonRootSymlinks commute" $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    createDirectoryLink "a1" (root </> "a" </> "link1")
                    let link = root </> "link"
                    forM_ [(r, n) | r <- [False, True], n <- [False, True]]
                        $ \(r, n) -> do
                            xs <- run
                                (followRootSymlink r . followNonRootSymlinks n)
                                link
                            ys <- run
                                (followNonRootSymlinks n . followRootSymlink r)
                                link
                            sort xs `shouldBe` sort ys

            it ("followRootSymlink True . followNonRootSymlinks True is"
                ++ " followSymlinks True") $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    createDirectoryLink "a1" (root </> "a" </> "link1")
                    let link = root </> "link"
                    xs <- run
                        (followRootSymlink True . followNonRootSymlinks True)
                        link
                    ys <- run (followSymlinks True) link
                    sort xs `shouldBe` sort ys
                    any (isUnder (link </> "link1")) xs `shouldBe` True

            it ("follows no symlink with followSymlinks False"
                ++ " . followRootSymlink True") $
                withTempDir $ \root -> do
                    makeFixture root
                    createDirectoryLink "a" (root </> "link")
                    let link = root </> "link"
                        opts = followSymlinks False . followRootSymlink True
                    run opts link `shouldReturn` [link]
#endif

main :: IO ()
main = hspec $ do
    describe "findEither" $ do
        it "lists the root as Left and a file as Right" $
            withTempDir $ \root -> do
                makeFixture root
                xs <- findEitherS id root
                Left root `elem` xs `shouldBe` True
                Right (root </> "f1") `elem` xs `shouldBe` True
#if !defined(CABAL_OS_WINDOWS)
        it "lists a symlink to a directory as Right" $
            withTempDir $ \root -> do
                makeFixture root
                createDirectoryLink "a" (root </> "link")
                xs <- findEitherS id root
                Right (root </> "link") `elem` xs `shouldBe` True
#endif
    describe "findChunked" $
        it "outputs no empty chunk" $ withTempDir $ \root -> do
            makeFixture root
            xs <- findChunkedS id root
            any null xs `shouldBe` False
    describe "findEitherChunked" $
        it "outputs no empty chunk" $ withTempDir $ \root -> do
            makeFixture root
            xs <- findEitherChunkedS id root
            any (either null null) xs `shouldBe` False
    forM_ traversals traversalSpec
    describe "unsupported traversal options" unsupportedSpec
    describe "depth limits" depthSpec
    describe "maxResults" maxResultsSpec
    describe "root" rootSpec
