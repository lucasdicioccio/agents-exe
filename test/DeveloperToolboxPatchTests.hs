{-# LANGUAGE OverloadedStrings #-}

-- | Unit tests for the DeveloperToolbox patch-file capability.
--
-- These tests cover both the happy path and the exact-context failure modes
-- that make 'patch-file' tricky to use in practice.  They are intended to
-- catch regressions in context matching, blank-line handling, trailing
-- context, multi-hunk application, and snapshot-based optimistic locking.
module DeveloperToolboxPatchTests where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import Prod.Tracer (silent)

import System.Agents.Base (DeveloperToolboxDescription (..), DeveloperToolCapability (..), FileSandboxConfig (..), FileSandboxSpec (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import System.Agents.Tools.DeveloperToolbox as DeveloperToolbox
import System.Agents.Tools.DeveloperToolbox.Types (PatchError (..), SnapshotRef (..))

-- | Toolbox with the patch-file capability enabled.
patchToolbox :: IO Toolbox
patchToolbox = do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "test-patch-developer"
                , developerToolboxDescription = "Test developer toolbox with patch-file"
                , developerToolboxCapabilities =
                    [ DevToolReadFileRange
                    , DevToolWriteFileRange
                    , DevToolPatchFile
                    ]
                , developerToolboxActivation = Nothing
                , developerToolboxBuildCommand = Nothing
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox =
                    Just $ InlineFileSandbox
                        FileSandboxConfig
                            { fsbPredicate = AlwaysAllow
                            , fsbMaxFileSize = Nothing
                            , fsbName = Nothing
                            }
                }
    result <- DeveloperToolbox.initializeToolbox silent desc
    case result of
        Left err -> error $ "Failed to initialize patch toolbox: " ++ err
        Right toolbox -> pure toolbox

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
    tmpDir <- createTempDirectory "/tmp" "devtoolbox-patch-test-"
    bracket
        (pure tmpDir)
        removeDirectoryRecursive
        action

withTestFile :: FilePath -> Text -> (FilePath -> IO a) -> IO a
withTestFile tmpDir content action = do
    let filePath = tmpDir </> "testfile.txt"
    Text.writeFile filePath content
    action filePath

applyPatch :: Toolbox -> FilePath -> Text -> Maybe SnapshotRef -> IO (Either DeveloperToolError PatchResult)
applyPatch = DeveloperToolbox.executePatchFile silent

tests :: TestTree
tests =
    testGroup
        "DeveloperToolbox Patch Tests"
        [ testCase "Simple replacement patch succeeds" testSimpleReplacementPatch
        , testCase "Missing blank line in context fails" testBlankLineContextMismatch
        , testCase "Wrong trailing context is ignored by fuzz" testTrailingContextMismatch
        , testCase "Wrong context on both sides of a one-line change fails" testBothSidesTooLittleLeft
        , testCase "Haskell comment removal is parsed correctly" testHaskellCommentRemoval
        , testCase "Multi-hunk patch with line insertions succeeds" testMultiHunkNoDrift
        , testCase "Expected snapshot mismatch is rejected" testExpectedSnapshotMismatch
        , testCase "Expected snapshot match succeeds" testExpectedSnapshotMatch
        , testCase "Exact header reports zero offset" testExactHeaderZeroOffset
        , testCase "Hunk with header too low is located below" testOffsetForward
        , testCase "Hunk with header too high is located above" testOffsetBackward
        , testCase "Header past end of file is located" testOffsetPastEnd
        , testCase "Later hunks reuse the first hunk's offset" testOffsetCarried
        , testCase "Nearest match to the header wins" testOffsetNearestWins
        , testCase "Context found nowhere still reports mismatch at header" testOffsetNoMatch
        , testCase "Located hunks that overlap are rejected" testOffsetOverlap
        , testCase "Exact match reports zero fuzz" testFuzzZeroWhenExact
        , testCase "Guessed leading context line is ignored" testFuzzLeadingGuess
        , testCase "Fuzz combines with an off-by-N header" testFuzzWithOffset
        , testCase "Guessed context on both sides is ignored" testFuzzBothSides
        , testCase "Inner context mismatch is not fuzzed" testFuzzNotInner
        , testCase "Removed line mismatch is not fuzzed" testFuzzNotRemoved
        ]

-- | Baseline: a well-formed patch with exact context applies cleanly.
testSimpleReplacementPatch :: Assertion
testSimpleReplacementPatch = withTempDir $ \tmpDir ->
    withTestFile tmpDir (Text.unlines ["line 1", "line 2", "line 3", "line 4"]) $ \filePath -> do
        toolbox <- patchToolbox
        let patch =
                Text.unlines
                    [ "--- a/file"
                    , "+++ b/file"
                    , "@@ -2,3 +2,4 @@"
                    , " line 2"
                    , "-line 3"
                    , "+line 3 new"
                    , "+line 3 extra"
                    , " line 4"
                    ]
        result <- applyPatch toolbox filePath patch Nothing
        case result of
            Left err -> assertFailure $ show err
            Right patchResult -> do
                patchHunksApplied patchResult @?= 1
                patchHunksRejected patchResult @?= 0
                content <- Text.readFile filePath
                let lines' = Text.lines content
                lines'
                    @?= [ "line 1"
                        , "line 2"
                        , "line 3 new"
                        , "line 3 extra"
                        , "line 4"
                        ]

-- | Reproduces the blank-line failure mode: a patch that omits a blank line
-- from the surrounding context is rejected with a clear context-mismatch
-- error instead of silently corrupting the file.
testBlankLineContextMismatch :: Assertion
testBlankLineContextMismatch = withTempDir $ \tmpDir ->
    withTestFile
        tmpDir
        (Text.unlines ["module Main where", "", "import Foo", "", "main = return ()"])
        $ \filePath -> do
            toolbox <- patchToolbox
            -- The patch context skips the blank line at line 2.
            let patch =
                    Text.unlines
                        [ "--- a/file"
                        , "+++ b/file"
                        , "@@ -1,3 +1,3 @@"
                        , " module Main where"
                        , "-import Foo"
                        , "+import Bar"
                        , " main = return ()"
                        ]
            result <- applyPatch toolbox filePath patch Nothing
            case result of
                Right _ -> assertFailure "Expected PatchContextMismatch for missing blank line"
                Left (PatchValidationError (PatchContextMismatch line _ expected actual)) -> do
                    line @?= 2
                    actual @?= [""]
                    expected @?= ["import Foo"]
                Left err ->
                    assertFailure $
                        "Expected PatchContextMismatch, got: " ++ show err
            -- The file must be left untouched.
            content <- Text.readFile filePath
            content
                @?= Text.unlines
                    ["module Main where", "", "import Foo", "", "main = return ()"]

-- | A patch that guesses the closing context incorrectly (e.g. a ')' that
-- does not exist in the file) still applies: the last context line is
-- ignored (fuzz 1) and the file keeps its actual line there.
testTrailingContextMismatch :: Assertion
testTrailingContextMismatch = withTempDir $ \tmpDir ->
    withTestFile
        tmpDir
        (Text.unlines ["takeParent :: Path -> Path", "takeParent path = dirname path", "", "filterPath :: Path -> Bool"])
        $ \filePath -> do
            toolbox <- patchToolbox
            -- The patch claims the changed line is followed by ')', but the
            -- file has a blank line there.
            let patch =
                    Text.unlines
                        [ "--- a/file"
                        , "+++ b/file"
                        , "@@ -1,3 +1,3 @@"
                        , " takeParent :: Path -> Path"
                        , "-takeParent path = dirname path"
                        , "+takeParent path = takeDirectory path"
                        , " )"
                        ]
            result <- applyPatch toolbox filePath patch Nothing
            case result of
                Left err -> assertFailure $ show err
                Right patchResult -> do
                    patchHunkOffsets patchResult @?= [0]
                    patchHunkFuzz patchResult @?= [1]
                    content <- Text.readFile filePath
                    Text.lines content
                        @?= ["takeParent :: Path -> Path", "takeParent path = takeDirectory path", "", "filterPath :: Path -> Bool"]

-- | Both context lines of a one-line change are wrong: ignoring them would
-- leave a single checked line for two ignored ones, so the hunk fails.
testBothSidesTooLittleLeft :: Assertion
testBothSidesTooLittleLeft = do
    result <- applyAndRead tenLines (Text.unlines ["@@ -4,3 +4,3 @@", " x4", "-l5", "+L5", " x6"])
    case result of
        Left (PatchValidationError (PatchContextMismatch line _ _ _)) -> line @?= 4
        other -> assertFailure $ "Expected PatchContextMismatch, got: " ++ show other

-- | Removed lines that start with '--' (typical of Haskell comments) must not
-- be confused with the '--- a/file' header.  This is a regression test for a
-- parser bug where any line beginning with '---' was treated as a file header
-- rather than a removed line.
testHaskellCommentRemoval :: Assertion
testHaskellCommentRemoval = withTempDir $ \tmpDir ->
    withTestFile
        tmpDir
        (Text.unlines ["module Main where", "-- old comment", "import Foo"])
        $ \filePath -> do
            toolbox <- patchToolbox
            let patch =
                    Text.unlines
                        [ "--- a/file"
                        , "+++ b/file"
                        , "@@ -2,1 +2,0 @@"
                        , "--- old comment"
                        ]
            result <- applyPatch toolbox filePath patch Nothing
            case result of
                Left err -> assertFailure $ show err
                Right patchResult -> do
                    patchHunksApplied patchResult @?= 1
                    content <- Text.readFile filePath
                    Text.lines content
                        @?= ["module Main where", "import Foo"]
-- | A single patch can contain several hunks that change line counts.  The
-- implementation applies them bottom-to-top so earlier hunks do not shift
-- the coordinates of later hunks.
testMultiHunkNoDrift :: Assertion
testMultiHunkNoDrift = withTempDir $ \tmpDir ->
    withTestFile tmpDir (Text.unlines ["one", "two", "three", "four", "five", "six"]) $ \filePath -> do
        toolbox <- patchToolbox
        let patch =
                Text.unlines
                    [ "--- a/file"
                    , "+++ b/file"
                    , "@@ -2,2 +2,3 @@"
                    , " two"
                    , "+two and a half"
                    , " three"
                    , "@@ -5,2 +6,3 @@"
                    , " five"
                    , "+five and a half"
                    , " six"
                    ]
        result <- applyPatch toolbox filePath patch Nothing
        case result of
            Left err -> assertFailure $ show err
            Right patchResult -> do
                patchHunksApplied patchResult @?= 2
                content <- Text.readFile filePath
                Text.lines content
                    @?= [ "one"
                        , "two"
                        , "two and a half"
                        , "three"
                        , "four"
                        , "five"
                        , "five and a half"
                        , "six"
                        ]

-- | If the caller passes an 'expected_snapshot_ref' that does not match the
-- current file, the patch is rejected before any context validation.
testExpectedSnapshotMismatch :: Assertion
testExpectedSnapshotMismatch = withTempDir $ \tmpDir ->
    withTestFile tmpDir (Text.unlines ["line 1", "line 2", "line 3"]) $ \filePath -> do
        toolbox <- patchToolbox
        let patch =
                Text.unlines
                    [ "--- a/file"
                    , "+++ b/file"
                    , "@@ -2,1 +2,1 @@"
                    , "-line 2"
                    , "+replaced"
                    ]
        let wrongRef = SnapshotRef "deadbeefdeadbeefdeadbeefdeadbeef"
        result <- applyPatch toolbox filePath patch (Just wrongRef)
        result <- applyPatch toolbox filePath patch (Just wrongRef)
        case result of
            Right _ -> assertFailure "Expected SnapshotMismatchError"
            Left (SnapshotMismatchError expected actual) -> do
                expected @?= wrongRef
                -- The actual ref should be the real MD5 of the file content.
                assertBool "actual snapshot ref should differ from wrong ref" $
                    actual /= wrongRef
            Left err ->
                assertFailure $
                    "Expected SnapshotMismatchError, got: " ++ show err

-- | When the caller passes the correct 'expected_snapshot_ref', the patch
-- succeeds and the result contains the before/after snapshot references.
testExpectedSnapshotMatch :: Assertion
testExpectedSnapshotMatch = withTempDir $ \tmpDir ->
    withTestFile tmpDir (Text.unlines ["line 1", "line 2", "line 3"]) $ \filePath -> do
        toolbox <- patchToolbox
        beforeBytes <- BS.readFile filePath
        let beforeRef = DeveloperToolbox.snapshotRef $ DeveloperToolbox.makeSnapshot beforeBytes
        let patch =
                Text.unlines
                    [ "--- a/file"
                    , "+++ b/file"
                    , "@@ -2,1 +2,1 @@"
                    , "-line 2"
                    , "+replaced"
                    ]
        result <- applyPatch toolbox filePath patch (Just beforeRef)
        case result of
            Left err -> assertFailure $ show err
            Right patchResult -> do
                patchBeforeSnapshotRef patchResult @?= Just beforeRef
                assertBool "after snapshot ref should differ from before" $
                    patchAfterSnapshotRef patchResult /= Just beforeRef
                content <- Text.readFile filePath
                assertBool "Should contain replaced line" $
                    "replaced" `Text.isInfixOf` content
                assertBool "Should not contain original line 2" $
                    not ("line 2" `Text.isInfixOf` content)


-- | A ten-line file, "l1" .. "l10".
tenLines :: Text
tenLines = Text.unlines [Text.pack ("l" ++ show i) | i <- [1 :: Int .. 10]]

-- | Apply a patch and return its offsets and the file's lines afterwards.
applyAndRead :: Text -> Text -> IO (Either DeveloperToolError ([Int], [Text]))
applyAndRead original patch = withTempDir $ \tmpDir ->
    withTestFile tmpDir original $ \filePath -> do
        toolbox <- patchToolbox
        result <- applyPatch toolbox filePath patch Nothing
        content <- Text.readFile filePath
        pure $ fmap (\r -> (patchHunkOffsets r, Text.lines content)) result

testExactHeaderZeroOffset :: Assertion
testExactHeaderZeroOffset = do
    result <- applyAndRead tenLines (Text.unlines ["@@ -4,3 +4,3 @@", " l4", "-l5", "+L5", " l6"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [0]
            take 6 lines' @?= ["l1", "l2", "l3", "l4", "L5", "l6"]

testOffsetForward :: Assertion
testOffsetForward = do
    -- The hunk really starts at line 6, the header says 3.
    result <- applyAndRead tenLines (Text.unlines ["@@ -3,3 +3,3 @@", " l6", "-l7", "+L7", " l8"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [3]
            drop 5 lines' @?= ["l6", "L7", "l8", "l9", "l10"]
            take 5 lines' @?= ["l1", "l2", "l3", "l4", "l5"]

testOffsetBackward :: Assertion
testOffsetBackward = do
    -- The hunk really starts at line 2, the header says 7.
    result <- applyAndRead tenLines (Text.unlines ["@@ -7,3 +7,4 @@", " l2", "-l3", "+L3a", "+L3b", " l4"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [-5]
            take 6 lines' @?= ["l1", "l2", "L3a", "L3b", "l4", "l5"]
            length lines' @?= 11

testOffsetPastEnd :: Assertion
testOffsetPastEnd = do
    result <- applyAndRead tenLines (Text.unlines ["@@ -40,2 +40,2 @@", " l9", "-l10", "+L10"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [-31]
            drop 8 lines' @?= ["l9", "L10"]

testOffsetCarried :: Assertion
testOffsetCarried = do
    -- The first hunk is found 2 lines below its header. "x" appears at
    -- lines 3, 7 and 9: on its own, the second hunk's header (4) is nearest
    -- to 3, but the first hunk's offset (+2) moves the guess to 6, nearest 7.
    let original = Text.unlines ["a", "b", "x", "c", "d", "e", "x", "f", "x"]
    let patch =
            Text.unlines
                [ "@@ -2,2 +2,2 @@"
                , " c"
                , "-d"
                , "+D"
                , "@@ -4,1 +4,1 @@"
                , "-x"
                , "+X"
                ]
    result <- applyAndRead original patch
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [2, 3]
            lines' @?= ["a", "b", "x", "c", "D", "e", "X", "f", "x"]

testOffsetNearestWins :: Assertion
testOffsetNearestWins = do
    -- "dup" occurs at lines 2 and 8; the header (6) is nearer to 8.
    let original = Text.unlines ["a", "dup", "b", "c", "d", "e", "f", "dup", "g"]
    result <- applyAndRead original (Text.unlines ["@@ -6,1 +6,1 @@", "-dup", "+DUP"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, lines') -> do
            offsets @?= [2]
            lines' @?= ["a", "dup", "b", "c", "d", "e", "f", "DUP", "g"]

testOffsetNoMatch :: Assertion
testOffsetNoMatch = do
    result <- applyAndRead tenLines (Text.unlines ["@@ -4,2 +4,2 @@", " l4", "-nope", "+yes"])
    case result of
        Right _ -> assertFailure "Expected PatchContextMismatch"
        Left (PatchValidationError (PatchContextMismatch line _ expected actual)) -> do
            line @?= 5
            expected @?= ["nope"]
            actual @?= ["l5"]
        Left err -> assertFailure $ "Expected PatchContextMismatch, got: " ++ show err

testOffsetOverlap :: Assertion
testOffsetOverlap = do
    -- Distinct headers, but both hunks are found at lines 5-6.
    let patch =
            Text.unlines
                [ "@@ -1,2 +1,2 @@"
                , " l5"
                , "-l6"
                , "+L6"
                , "@@ -8,2 +8,2 @@"
                , "-l5"
                , "+L5"
                , " l6"
                ]
    result <- applyAndRead tenLines patch
    case result of
        Left (PatchValidationError (PatchHunkOverlap _ _)) -> pure ()
        other -> assertFailure $ "Expected PatchHunkOverlap, got: " ++ show other

-- | Apply a patch and return its offsets, fuzz and the file's lines afterwards.
applyAndReadFuzz :: Text -> Text -> IO (Either DeveloperToolError ([Int], [Int], [Text]))
applyAndReadFuzz original patch = withTempDir $ \tmpDir ->
    withTestFile tmpDir original $ \filePath -> do
        toolbox <- patchToolbox
        result <- applyPatch toolbox filePath patch Nothing
        content <- Text.readFile filePath
        pure $ fmap (\r -> (patchHunkOffsets r, patchHunkFuzz r, Text.lines content)) result

testFuzzZeroWhenExact :: Assertion
testFuzzZeroWhenExact = do
    result <- applyAndReadFuzz tenLines (Text.unlines ["@@ -3,3 +3,3 @@", " l6", "-l7", "+L7", " l8"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, fuzz, _) -> do
            offsets @?= [3]
            fuzz @?= [0]

testFuzzLeadingGuess :: Assertion
testFuzzLeadingGuess = do
    -- Files sweep #2: the model read l4..l6 and guessed line 3.
    result <- applyAndReadFuzz tenLines (Text.unlines ["@@ -3,4 +3,4 @@", " guessed", " l4", "-l5", "+L5", " l6"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, fuzz, lines') -> do
            offsets @?= [0]
            fuzz @?= [1]
            take 7 lines' @?= ["l1", "l2", "l3", "l4", "L5", "l6", "l7"]
            length lines' @?= 10

testFuzzWithOffset :: Assertion
testFuzzWithOffset = do
    -- The header says 1, the hunk (with its guessed first line) belongs at 6.
    result <- applyAndReadFuzz tenLines (Text.unlines ["@@ -1,4 +1,4 @@", " guessed", " l7", "-l8", "+L8", " l9"])
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, fuzz, lines') -> do
            offsets @?= [5]
            fuzz @?= [1]
            drop 5 lines' @?= ["l6", "l7", "L8", "l9", "l10"]

testFuzzBothSides :: Assertion
testFuzzBothSides = do
    let patch = Text.unlines ["@@ -3,5 +3,5 @@", " guessed", " l4", "-l5", "+L5", " l6", " guessed too"]
    result <- applyAndReadFuzz tenLines patch
    case result of
        Left err -> assertFailure $ show err
        Right (offsets, fuzz, lines') -> do
            offsets @?= [0]
            fuzz @?= [2]
            take 8 lines' @?= ["l1", "l2", "l3", "l4", "L5", "l6", "l7", "l8"]

testFuzzNotInner :: Assertion
testFuzzNotInner = do
    -- The context between the two changes is wrong: never ignored.
    let patch = Text.unlines ["@@ -4,5 +4,5 @@", " l4", "-l5", "+L5", " WRONG", "-l7", "+L7", " l8"]
    result <- applyAndReadFuzz tenLines patch
    case result of
        Left (PatchValidationError (PatchContextMismatch line _ _ _)) -> line @?= 6
        other -> assertFailure $ "Expected PatchContextMismatch, got: " ++ show other

testFuzzNotRemoved :: Assertion
testFuzzNotRemoved = do
    let patch = Text.unlines ["@@ -4,4 +4,4 @@", " l4", " l5", "-WRONG", "+L6", " l7"]
    result <- applyAndReadFuzz tenLines patch
    case result of
        Left (PatchValidationError (PatchContextMismatch line _ _ _)) -> line @?= 6
        other -> assertFailure $ "Expected PatchContextMismatch, got: " ++ show other
