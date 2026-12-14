{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the search-files capability of the DeveloperToolbox.
module DeveloperToolboxSearchTests (tests) where

import Control.Exception (bracket)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing, createDirectoryLink, createFileLink, removeDirectoryRecursive)
import System.Timeout (timeout)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import System.Process (callProcess)
import Test.Tasty
import Test.Tasty.HUnit

import Prod.Tracer (silent)

import System.Agents.Base (DeveloperToolCapability (..), DeveloperToolboxDescription (..), FileSandboxConfig (..), FileSandboxSpec (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import System.Agents.Session.Types (newSessionId, newTurnId)
import System.Agents.Base (newConversationId)
import qualified System.Agents.ToolRegistration as ToolReg
import qualified System.Agents.ToolSchema as ToolSchema
import System.Agents.Tools.Base (CallResult (..), Tool (..))
import System.Agents.Tools.Context (ToolCall (..), mkMinimalContext)
import System.Agents.Tools.DeveloperToolbox as DeveloperToolbox
import System.Agents.Tools.DirectoryListing (
    DirectoryListingResult (..),
    FileEntry (..),
    FileType (..),
    ListDirectoryOp (..),
    IgnoreSource (..),
    IgnoredPaths (..),
    isSkippedPath,
    parseGitIgnoredOutput,
    ListingArgs (..),
    defaultListingArgs,
    defaultListingMaxEntries,
    listingMaxBytes,
    maxListingMaxEntries,
    parseListingArgs,
 )
import qualified System.Agents.Base as Base
import qualified ShowFileTests
import qualified System.Agents.Tools.DirectoryListing as DirectoryListing
import qualified System.Agents.Tools.SystemToolbox as SystemTools

tests :: TestTree
tests =
    testGroup
        "DeveloperToolbox search-files"
        [ testCase "a file search returns numbered matching lines" testFileSearch
        , testCase "a directory search returns path:line matches and skips hidden and binary files" testDirectorySearch
        , testCase "name_patterns restricts a directory search" testNamePatterns
        , testCase "ignore_case and regex" testIgnoreCaseAndRegex
        , testCase "empty pattern and invalid regex are refused" testBadPatterns
        , testCase "no match gives a hint" testNoMatchHint
        , testCase "matches are capped, with a hint" testCap
        , testCase "max_results is clamped" testClamp
        , testCase "a path outside the sandbox is refused" testSandboxRefused
        , testCase "files outside the sandbox are skipped in a directory search" testSandboxSkipsFiles
        , testCase "without a FileSandbox, search-files is denied by default" testDefaultDeny
        , testCase "the capability must be enabled" testNotEnabled
        , testCase "ToolRegistration dispatches search-files" testDispatch
        , testCase "dispatch names a missing pattern" testDispatchMissingPattern
        , testCase "the tool schema declares pattern only with search-files" testSchema
        , testCase "a capped read points to search-files when enabled" testReadHint
        , testCase "a disabled capability is refused before its arguments are checked" testDisabledBeforeArgs
        , testCase "the schema names no disabled capability" testSchemaNamesOnlyEnabled
        , discoveryTests
        , symlinkTests
        , ignoredTests
        ]

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

mkToolbox :: [DeveloperToolCapability] -> PathPredicate -> IO Toolbox
mkToolbox caps predicate = do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "search-test"
                , developerToolboxDescription = "search test toolbox"
                , developerToolboxCapabilities = caps
                , developerToolboxActivation = Nothing
                , developerToolboxBuildCommand = Nothing
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox =
                    Just $
                        InlineFileSandbox
                            FileSandboxConfig
                                { fsbPredicate = predicate
                                , fsbMaxFileSize = Nothing
                                , fsbName = Nothing
                                }
                }
    r <- DeveloperToolbox.initializeToolbox silent desc
    either (\e -> error ("init failed: " <> e)) pure r

searchToolbox :: IO Toolbox
searchToolbox = mkToolbox [DevToolSearchFiles, DevToolReadFileRange] AlwaysAllow

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir =
    bracket (createTempDirectory "/tmp" "devtoolbox-search-") removeDirectoryRecursive

-- | A tree: a.hs, sub/b.hs, sub/notes.txt, .hidden/c.hs, bin.dat
withTree :: (FilePath -> IO a) -> IO a
withTree action = withTempDir $ \root -> do
    createDirectoryIfMissing True (root </> "sub")
    createDirectoryIfMissing True (root </> ".hidden")
    Text.writeFile (root </> "a.hs") "module A where\nfoo = hasCapability x\nbar = 1\n"
    Text.writeFile (root </> "sub" </> "b.hs") "import A\nbaz = hasCapability y\n"
    Text.writeFile (root </> "sub" </> "notes.txt") "remember hasCapability\n"
    Text.writeFile (root </> ".hidden" </> "c.hs") "hasCapability hidden\n"
    BS.writeFile (root </> "bin.dat") (BS.pack [104, 97, 115, 0, 67, 97, 112])
    action root

search :: Toolbox -> FilePath -> Text -> SearchOptions -> IO SearchResult
search tb p pat opts = do
    r <- executeSearchFiles silent tb p pat opts
    either (\e -> assertFailure ("search failed: " <> show e)) pure r

matchLines :: SearchResult -> [Text]
matchLines = Text.lines . searchMatches

runTool :: Toolbox -> Aeson.Object -> IO (CallResult ToolCall)
runTool toolbox args = do
    regs <- ToolReg.registerDeveloperTools toolbox
    case regs of
        Right (reg : _) -> do
            sid <- newSessionId
            cid <- newConversationId
            tid <- newTurnId
            let name = ToolSchema.getToolName $ ToolSchema.toolDescriptionName $ ToolReg.declareTool reg
                call = ToolCall{callToolName = name, callArgs = Aeson.Object args}
            case ToolReg.findTool reg call of
                Nothing -> assertFailure "tool not found"
                Just tool -> do
                    let ctx = mkMinimalContext sid cid tid (\_ _ -> pure (error "no portal"))
                    toolRun tool silent ctx (Aeson.Object args)
        other -> assertFailure ("registration: " <> show (fmap length other))

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

testFileSearch :: Assertion
testFileSearch = withTree $ \root -> do
    tb <- searchToolbox
    r <- search tb (root </> "a.hs") "hasCapability" defaultSearchOptions
    matchLines r @?= ["2\tfoo = hasCapability x"]
    searchMatchCount r @?= 1
    searchTotalMatches r @?= 1
    searchFilesSearched r @?= 1
    searchTruncated r @?= False
    searchHint r @?= Nothing

testDirectorySearch :: Assertion
testDirectorySearch = withTree $ \root -> do
    tb <- searchToolbox
    r <- search tb root "hasCapability" defaultSearchOptions
    matchLines r
        @?= [ Text.pack (root </> "a.hs") <> ":2\tfoo = hasCapability x"
            , Text.pack (root </> "sub" </> "b.hs") <> ":2\tbaz = hasCapability y"
            , Text.pack (root </> "sub" </> "notes.txt") <> ":1\tremember hasCapability"
            ]
    searchFilesWithMatches r @?= 3
    -- bin.dat is read-listed but skipped as binary; .hidden is not listed
    searchFilesSkipped r @?= 1
    searchFilesSearched r @?= 3

testNamePatterns :: Assertion
testNamePatterns = withTree $ \root -> do
    tb <- searchToolbox
    r <- search tb root "hasCapability" defaultSearchOptions{searchNamePatterns = ["*.hs"]}
    searchTotalMatches r @?= 2
    assertBool "no txt match" $ not (any ("notes.txt" `Text.isInfixOf`) (matchLines r))

testIgnoreCaseAndRegex :: Assertion
testIgnoreCaseAndRegex = withTree $ \root -> do
    tb <- searchToolbox
    let f = root </> "a.hs"
    r1 <- search tb f "HASCAPABILITY" defaultSearchOptions
    searchTotalMatches r1 @?= 0
    r2 <- search tb f "HASCAPABILITY" defaultSearchOptions{searchIgnoreCase = True}
    searchTotalMatches r2 @?= 1
    r3 <- search tb f "^(foo|bar) =" defaultSearchOptions{searchRegex = True}
    map (Text.takeWhile (/= '\t')) (matchLines r3) @?= ["2", "3"]
    -- the same text as a literal finds nothing
    r4 <- search tb f "^(foo|bar) =" defaultSearchOptions
    searchTotalMatches r4 @?= 0
    r5 <- search tb f "hascap" defaultSearchOptions{searchRegex = True, searchIgnoreCase = True}
    searchTotalMatches r5 @?= 1

testBadPatterns :: Assertion
testBadPatterns = withTree $ \root -> do
    tb <- searchToolbox
    e1 <- executeSearchFiles silent tb root "" defaultSearchOptions
    case e1 of
        Left (ValidationError _) -> pure ()
        other -> assertFailure ("expected a validation error, got " <> show (fmap searchMatches other))
    e2 <- executeSearchFiles silent tb root "(unclosed" defaultSearchOptions{searchRegex = True}
    case e2 of
        Left (ValidationError msg) -> assertBool "mentions regex" ("regex" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a validation error, got " <> show (fmap searchMatches other))

testNoMatchHint :: Assertion
testNoMatchHint = withTree $ \root -> do
    tb <- searchToolbox
    r <- search tb (root </> "a.hs") "nothingLikeThis" defaultSearchOptions
    searchTotalMatches r @?= 0
    case searchHint r of
        Just h -> assertBool (show h) ("ignore_case=true" `Text.isInfixOf` h)
        Nothing -> assertFailure "expected a hint"

testCap :: Assertion
testCap = withTempDir $ \root -> do
    tb <- searchToolbox
    let f = root </> "big.txt"
    Text.writeFile f (Text.unlines [Text.pack ("match " <> show i) | i <- [1 .. 300 :: Int]])
    r <- search tb f "match" defaultSearchOptions
    searchMatchCount r @?= defaultSearchMaxResults
    searchTotalMatches r @?= 300
    searchTruncated r @?= True
    assertBool "hint" (isJust (searchHint r))
    -- the byte cap holds for long lines too
    let g = root </> "wide.txt"
    Text.writeFile g (Text.unlines (replicate 200 (Text.replicate 1000 "x")))
    r2 <- search tb g "x" defaultSearchOptions{searchMaxResults = 200}
    assertBool "within 16 KB" (BS.length (Text.encodeUtf8 (searchMatches r2)) <= 16384)
    searchTruncated r2 @?= True
    -- long lines are clipped
    assertBool "clipped" (all (\l -> Text.length l < 260) (matchLines r2))

testClamp :: Assertion
testClamp = withTempDir $ \root -> do
    tb <- searchToolbox
    let f = root </> "big.txt"
    Text.writeFile f (Text.unlines (replicate 500 "m"))
    r <- search tb f "m" defaultSearchOptions{searchMaxResults = 10000}
    searchMatchCount r @?= maxSearchMaxResults
    r0 <- search tb f "m" defaultSearchOptions{searchMaxResults = 0}
    searchMatchCount r0 @?= 1

testSandboxRefused :: Assertion
testSandboxRefused = withTree $ \root -> do
    tb <- mkToolbox [DevToolSearchFiles] (DirectoryRecursive (root </> "sub"))
    r <- executeSearchFiles silent tb root "hasCapability" defaultSearchOptions
    case r of
        Left (FileAccessDeniedError _ _) -> pure ()
        other -> assertFailure ("expected access denied, got " <> show (fmap searchMatches other))
    ok <- search tb (root </> "sub") "hasCapability" defaultSearchOptions
    searchTotalMatches ok @?= 2

testSandboxSkipsFiles :: Assertion
testSandboxSkipsFiles = withTree $ \root -> do
    -- A link inside the sandbox to a file outside it: listed, but not read.
    tb <- mkToolbox [DevToolSearchFiles] (DirectoryRecursive (root </> "sub"))
    createFileLink (root </> "a.hs") (root </> "sub" </> "link.hs")
    r <- search tb (root </> "sub") "hasCapability" defaultSearchOptions
    searchTotalMatches r @?= 2
    searchFilesSkipped r @?= 1
    assertBool "a.hs not shown" (not (any ("foo =" `Text.isInfixOf`) (matchLines r)))

testDefaultDeny :: Assertion
testDefaultDeny = withTree $ \root -> do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "search-test"
                , developerToolboxDescription = "search test toolbox"
                , developerToolboxCapabilities = [DevToolSearchFiles]
                , developerToolboxActivation = Nothing
                , developerToolboxBuildCommand = Nothing
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox = Nothing
                }
    tb <- DeveloperToolbox.initializeToolbox silent desc >>= either (assertFailure . show) pure
    r <- executeSearchFiles silent tb root "hasCapability" defaultSearchOptions
    case r of
        Left (FileAccessDeniedError _ _) -> pure ()
        other -> assertFailure ("expected access denied, got " <> show (fmap searchMatches other))

testNotEnabled :: Assertion
testNotEnabled = withTree $ \root -> do
    tb <- mkToolbox [DevToolReadFileRange] AlwaysAllow
    r <- executeSearchFiles silent tb root "x" defaultSearchOptions
    case r of
        Left (CapabilityNotEnabledError _) -> pure ()
        other -> assertFailure ("expected capability error, got " <> show (fmap searchMatches other))

testDispatch :: Assertion
testDispatch = withTree $ \root -> do
    tb <- searchToolbox
    res <-
        runTool tb $
            KeyMap.fromList
                [ ("capability", Aeson.String "search-files")
                , ("path", Aeson.String (Text.pack root))
                , ("pattern", Aeson.String "hascapability")
                , ("ignore_case", Aeson.String "true")
                , ("max_results", Aeson.String "2")
                , ("name_patterns", Aeson.toJSON ["*.hs" :: Text])
                ]
    case res of
        DeveloperToolSearchResult _ r -> do
            searchMatchCount r @?= 2
            searchTotalMatches r @?= 2
        other -> assertFailure ("expected a search result, got " <> show other)

testDispatchMissingPattern :: Assertion
testDispatchMissingPattern = withTree $ \root -> do
    tb <- searchToolbox
    res <-
        runTool tb $
            KeyMap.fromList
                [ ("capability", Aeson.String "search-files")
                , ("path", Aeson.String (Text.pack root))
                ]
    case res of
        DeveloperToolError _ (ValidationError msg) -> assertBool (show msg) ("'pattern'" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a validation error, got " <> show other)

testSchema :: Assertion
testSchema = do
    let keys tb = case ToolReg.registerDeveloperTool tb of
            Right reg -> map ToolSchema.propertyKey (ToolSchema.toolDescriptionParamProperties (ToolReg.declareTool reg))
            Left _ -> []
    with <- searchToolbox
    without <- mkToolbox [DevToolReadFileRange] AlwaysAllow
    assertBool "pattern declared" ("pattern" `elem` keys with)
    assertBool "name_patterns declared" ("name_patterns" `elem` keys with)
    assertBool "no pattern without search-files" (not ("pattern" `elem` keys without))
    assertBool "no name_patterns without search or listing" (not ("name_patterns" `elem` keys without))

testReadHint :: Assertion
testReadHint = withTempDir $ \root -> do
    let f = root </> "long.txt"
    Text.writeFile f (Text.unlines (replicate 1000 "line"))
    let hintOf tb = do
            r <- executeReadFileRange silent tb f ""
            either (\e -> assertFailure (show e)) (pure . readFileHint) r
    withSearch <- searchToolbox
    h1 <- hintOf withSearch
    assertBool (show h1) (maybe False ("search-files" `Text.isInfixOf`) h1)
    withoutSearch <- mkToolbox [DevToolReadFileRange] AlwaysAllow
    h2 <- hintOf withoutSearch
    assertBool (show h2) (maybe False (not . ("search-files" `Text.isInfixOf`)) h2)

-- | A call to a disabled capability gets CapabilityNotEnabledError straight
-- away, even when its arguments are missing (feature dcbfcb1c).
testDisabledBeforeArgs :: Assertion
testDisabledBeforeArgs = do
    tb <- mkToolbox [DevToolReadFileRange] AlwaysAllow
    let expectNotEnabled name args = do
            res <- runTool tb (KeyMap.fromList (("capability", Aeson.String name) : args))
            case res of
                DeveloperToolError _ (CapabilityNotEnabledError c) -> c @?= name
                other -> assertFailure ("expected CapabilityNotEnabledError for " <> Text.unpack name <> ", got " <> show other)
    expectNotEnabled "search-files" []
    expectNotEnabled "search-files" [("path", Aeson.String "/tmp")]
    expectNotEnabled "write-file-range" []
    expectNotEnabled "patch-file" [("path", Aeson.String "/tmp/x")]
    expectNotEnabled "restore-file" []
    expectNotEnabled "help" []
    -- An enabled capability still validates its arguments.
    res <- runTool tb (KeyMap.fromList [("capability", Aeson.String "read-file-range")])
    case res of
        DeveloperToolError _ (ValidationError msg) -> assertBool (show msg) ("'path'" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a validation error, got " <> show other)

{- | No parameter description, and not the tool description, names a
capability the toolbox does not enable (feature dcbfcb1c). @snapshot@ and
@help@ are left out of the check: they are also ordinary words
(@snapshot_ref@, "helpful"). @build-command@ is too: it needs a configured
command to be enabled at all.
-}
testSchemaNamesOnlyEnabled :: Assertion
testSchemaNamesOnlyEnabled = do
    let checked =
            [ DevToolShowSpec
            , DevToolValidateAgent
            , DevToolCreateAgent
            , DevToolCreateTool
            , DevToolReadFileRange
            , DevToolWriteFileRange
            , DevToolPatchFile
            , DevToolRestoreFile
            , DevToolListDirectory
            , DevToolTraverseDirectory
            , DevToolSearchFiles
            ]
        subsets =
            [[c] | c <- checked]
                ++ [ [DevToolReadFileRange, DevToolWriteFileRange, DevToolPatchFile]
                   , [DevToolReadFileRange, DevToolListDirectory, DevToolTraverseDirectory]
                   , [DevToolWriteFileRange, DevToolRestoreFile]
                   , [DevToolPatchFile, DevToolSearchFiles]
                   , filter (/= DevToolSearchFiles) checked
                   ]
    mapM_
        ( \caps -> do
            tb <- mkToolbox caps AlwaysAllow
            case ToolReg.registerDeveloperTool tb of
                Left e -> assertFailure e
                Right reg -> do
                    let decl = ToolReg.declareTool reg
                        texts =
                            ToolSchema.toolDescriptionText decl
                                : map ToolSchema.propertyDescription (ToolSchema.toolDescriptionParamProperties decl)
                    sequence_
                        [ assertBool
                            ("enabled " <> show caps <> ", schema names " <> Text.unpack (capabilityToName c) <> " in: " <> Text.unpack t)
                            (not (capabilityToName c `Text.isInfixOf` t))
                        | c <- checked
                        , c `notElem` caps
                        , t <- texts
                        ]
        )
        subsets

-------------------------------------------------------------------------------
-- File discovery (upkeep sweep #2): the shapes a ~25B model writes
-------------------------------------------------------------------------------

discoveryTests :: TestTree
discoveryTests =
    testGroup
        "file discovery arguments"
        [ testCase "search-files without path searches the current directory" testSearchDefaultPath
        , testCase "list-directory arguments: default path, string booleans, bare-string pattern" testListingArgs
        , testCase "list-directory dispatch takes a bare-string name_patterns and sorts by path" testListDispatchBarePattern
        , testCase "a toolbox with no file access says so" testDenyAllExplained
        , testCase "system list-directory declares name_patterns, not the ignored order_by" testSystemListSchema
        , testCase "list-directory: max_entries is read leniently and clamped" testMaxEntriesArg
        , testCase "list-directory is compact by default, full metadata with details=true" testCompactListing
        , testCase "a recursive listing is capped, with the busiest subdirectories in the hint" testListingCapped
        , testCase "traverse-directory takes max_entries" testTraverseCapped
        , testCase "a detailed listing stays within the byte budget" testListingByteBudget
        ]

obj :: [(Aeson.Key, Aeson.Value)] -> Aeson.Object
obj = KeyMap.fromList

testSearchDefaultPath :: Assertion
testSearchDefaultPath = do
    case parseSearchParams (obj [("pattern", Aeson.String "foo")]) of
        Right (p, pat, _) -> do
            p @?= "."
            pat @?= "foo"
        Left e -> assertFailure (show e)
    case parseSearchParams (obj [("pattern", Aeson.String "foo"), ("path", Aeson.Number 3)]) of
        Left msg -> assertBool (show msg) ("'path'" `Text.isInfixOf` msg)
        Right _ -> assertFailure "a non-string path must be refused"

testListingArgs :: Assertion
testListingArgs = do
    parseListingArgs (obj []) @?= Right (defaultListingArgs ".")
    parseListingArgs
        (obj [("path", Aeson.String "docs"), ("recursive", Aeson.String "true"), ("include_hidden", Aeson.Bool True), ("name_patterns", Aeson.String "*.md")])
        @?= Right ((defaultListingArgs "docs"){listingArgRecursive = True, listingArgIncludeHidden = True, listingArgNamePatterns = ["*.md"]})
    parseListingArgs (obj [("path", Aeson.String "src"), ("name_patterns", Aeson.toJSON ["*.hs" :: Text, "*.md"])])
        @?= Right ((defaultListingArgs "src"){listingArgNamePatterns = ["*.hs", "*.md"]})
    case parseListingArgs (obj [("path", Aeson.Bool True)]) of
        Left msg -> assertBool (show msg) ("'path'" `Text.isInfixOf` msg)
        Right a -> assertFailure ("expected a refusal, got " <> show a)

testListDispatchBarePattern :: Assertion
testListDispatchBarePattern = withTree $ \root -> do
    tb <- mkToolbox [DevToolListDirectory] AlwaysAllow
    res <-
        runTool tb $
            obj
                [ ("capability", Aeson.String "list-directory")
                , ("path", Aeson.String (Text.pack root))
                , ("recursive", Aeson.String "true")
                , ("name_patterns", Aeson.String "*.hs")
                ]
    case res of
        DeveloperToolDirectoryListingResult _ r -> do
            map fileEntryPath (listingEntries r) @?= [root </> "a.hs", root </> "sub" </> "b.hs"]
        other -> assertFailure ("expected a listing, got " <> show other)

testDenyAllExplained :: Assertion
testDenyAllExplained = withTree $ \root -> do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "deny-test"
                , developerToolboxDescription = "no sandbox"
                , developerToolboxCapabilities = [DevToolListDirectory, DevToolSearchFiles]
                , developerToolboxActivation = Nothing
                , developerToolboxBuildCommand = Nothing
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox = Nothing
                }
    tb <- DeveloperToolbox.initializeToolbox silent desc >>= either (assertFailure . show) pure
    listed <- executeListDirectory tb (defaultListingArgs root)
    case listed of
        Left (DirectoryScopeError msg) -> assertBool (show msg) ("no file access configured" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap listingEntryCount other))
    searched <- executeSearchFiles silent tb root "x" defaultSearchOptions
    case searched of
        Left (FileAccessDeniedError _ msg) -> assertBool (show msg) ("no file access configured" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap searchMatches other))
    -- A sandbox that allows some paths names the refused one instead.
    narrow <- mkToolbox [DevToolListDirectory] (DirectoryRecursive (root </> "sub"))
    outside <- executeListDirectory narrow (defaultListingArgs (root </> ".hidden"))
    case outside of
        Left (DirectoryScopeError msg) -> assertBool (show msg) (Text.pack (root </> ".hidden") `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap listingEntryCount other))

testSystemListSchema :: Assertion
testSystemListSchema = do
    box <- ShowFileTests.showFileToolbox [Base.SystemToolListDirectory] Nothing Nothing
    regs <- ToolReg.registerSystemTools box >>= either assertFailure pure
    let keys = concatMap (map ToolSchema.propertyKey . ToolSchema.toolDescriptionParamProperties . ToolReg.declareTool) regs
    assertBool (show keys) ("name_patterns" `elem` keys)
    assertBool (show keys) ("order_by" `notElem` keys)
    assertBool (show keys) ("max_entries" `elem` keys)
    assertBool (show keys) ("details" `elem` keys)

testMaxEntriesArg :: Assertion
testMaxEntriesArg = do
    let maxOf o = either (const (-1)) listingArgMaxEntries (parseListingArgs (obj o))
    maxOf [] @?= defaultListingMaxEntries
    maxOf [("max_entries", Aeson.Number 7)] @?= 7
    maxOf [("max_entries", Aeson.String "12")] @?= 12
    maxOf [("max_entries", Aeson.Number 50000)] @?= maxListingMaxEntries
    maxOf [("max_entries", Aeson.Number 0)] @?= defaultListingMaxEntries
    maxOf [("max_entries", Aeson.String "lots")] @?= defaultListingMaxEntries
    either (const False) listingArgDetails (parseListingArgs (obj [("details", Aeson.String "true")])) @?= True

-- | The JSON a listing call returns to the model.
listingJson :: CallResult ToolCall -> IO Aeson.Object
listingJson res = case res of
    DeveloperToolDirectoryListingResult _ r -> case Aeson.toJSON r of
        Aeson.Object o -> pure o
        other -> assertFailure ("not an object: " <> show other)
    other -> assertFailure ("expected a listing, got " <> show other)

testCompactListing :: Assertion
testCompactListing = withTree $ \root -> do
    tb <- mkToolbox [DevToolListDirectory] AlwaysAllow
    let call extra = runTool tb (obj ([("capability", Aeson.String "list-directory"), ("path", Aeson.String (Text.pack root))] ++ extra))
    compact <- call [] >>= listingJson
    case KeyMap.lookup "listing" compact of
        Just (Aeson.String l) ->
            Text.lines l
                @?= [ Text.pack (root </> "a.hs") <> "\t" <> Text.pack (show (BS.length (Text.encodeUtf8 "module A where\nfoo = hasCapability x\nbar = 1\n")))
                    , Text.pack (root </> "bin.dat") <> "\t7"
                    , Text.pack (root </> "sub") <> "/"
                    ]
        other -> assertFailure ("expected a listing text, got " <> show other)
    assertBool "no entries objects by default" (not (KeyMap.member "entries" compact))
    KeyMap.lookup "truncated" compact @?= Just (Aeson.Bool False)
    assertBool "no hint when nothing is left out" (not (KeyMap.member "hint" compact))
    detailed <- call [("details", Aeson.Bool True)] >>= listingJson
    assertBool "no listing text with details" (not (KeyMap.member "listing" detailed))
    case KeyMap.lookup "entries" detailed of
        Just (Aeson.Array es) -> do
            length es @?= 3
            case toList es of
                Aeson.Object e : _ -> assertBool (show e) (KeyMap.member "permissions" e && KeyMap.member "modifiedTime" e)
                _ -> assertFailure "expected entry objects"
        other -> assertFailure ("expected entries, got " <> show other)

-- | A tree with 30 files under big/ and 2 under small/.
withBigTree :: (FilePath -> IO a) -> IO a
withBigTree action = withTempDir $ \root -> do
    createDirectoryIfMissing True (root </> "big")
    createDirectoryIfMissing True (root </> "small")
    mapM_ (\i -> Text.writeFile (root </> "big" </> ("f" <> show (i :: Int) <> ".txt")) "x") [10 .. 39]
    mapM_ (\i -> Text.writeFile (root </> "small" </> ("g" <> show (i :: Int) <> ".hs")) "y") [1, 2]
    action root

testListingCapped :: Assertion
testListingCapped = withBigTree $ \root -> do
    tb <- mkToolbox [DevToolListDirectory] AlwaysAllow
    res <-
        runTool tb $
            obj
                [ ("capability", Aeson.String "list-directory")
                , ("path", Aeson.String (Text.pack root))
                , ("recursive", Aeson.Bool True)
                , ("max_entries", Aeson.Number 10)
                ]
    case res of
        DeveloperToolDirectoryListingResult _ r -> do
            length (listingEntries r) @?= 10
            listingEntryCount r @?= 34
            -- sorted by path: big/ first, then its files
            map fileEntryPath (take 2 (listingEntries r)) @?= [root </> "big", root </> "big" </> "f10.txt"]
        other -> assertFailure ("expected a listing, got " <> show other)
    o <- listingJson res
    KeyMap.lookup "truncated" o @?= Just (Aeson.Bool True)
    KeyMap.lookup "shown" o @?= Just (Aeson.Number 10)
    case KeyMap.lookup "hint" o of
        Just (Aeson.String h) -> do
            assertBool (show h) ("big/ (30), small/ (2)" `Text.isInfixOf` h)
            assertBool (show h) ("name_patterns" `Text.isInfixOf` h)
            assertBool (show h) ("recursive=false" `Text.isInfixOf` h)
            assertBool (show h) ("max_entries" `Text.isInfixOf` h)
        other -> assertFailure ("expected a hint, got " <> show other)
    -- the default cap leaves this small tree whole
    whole <- executeListDirectory tb ((defaultListingArgs root){listingArgRecursive = True})
    fmap (\r -> (length (listingEntries r), listingHint r)) whole @?= Right (34, Nothing)

testTraverseCapped :: Assertion
testTraverseCapped = withBigTree $ \root -> do
    tb <- mkToolbox [DevToolTraverseDirectory] AlwaysAllow
    o <-
        runTool tb (obj [("capability", Aeson.String "traverse-directory"), ("path", Aeson.String (Text.pack root)), ("max_entries", Aeson.String "5")])
            >>= listingJson
    KeyMap.lookup "shown" o @?= Just (Aeson.Number 5)
    KeyMap.lookup "entryCount" o @?= Just (Aeson.Number 34)
    case KeyMap.lookup "hint" o of
        Just (Aeson.String h) -> do
            assertBool (show h) ("Narrow 'path'" `Text.isInfixOf` h)
            -- traverse-directory has no name_patterns or recursive=false to offer
            assertBool (show h) (not ("recursive=false" `Text.isInfixOf` h))
        other -> assertFailure ("expected a hint, got " <> show other)

testListingByteBudget :: Assertion
testListingByteBudget = withTempDir $ \root -> do
    mapM_ (\i -> Text.writeFile (root </> ("file-number-" <> show (i :: Int) <> ".txt")) "z") [1 .. 300]
    tb <- mkToolbox [DevToolListDirectory] AlwaysAllow
    o <-
        runTool tb (obj [("capability", Aeson.String "list-directory"), ("path", Aeson.String (Text.pack root)), ("details", Aeson.Bool True), ("max_entries", Aeson.Number 1000)])
            >>= listingJson
    KeyMap.lookup "truncated" o @?= Just (Aeson.Bool True)
    let size = BS.length (BS.toStrict (Aeson.encode o))
    assertBool ("listing of " <> show size <> " bytes") (size < listingMaxBytes + 2048)

-------------------------------------------------------------------------------
-- Listing-only toolboxes and symlinks
-------------------------------------------------------------------------------

symlinkTests :: TestTree
symlinkTests =
    testGroup
        "listing sandbox default and symlinks"
        [ testCase "a listing-only toolbox without a FileSandbox lists nothing" testListingOnlyDenied
        , testCase "a relative symlink resolves against the link's directory" testRelativeSymlink
        , testCase "a link to an enclosing directory is not followed" testSymlinkCycle
        , testCase "a broken link is listed as a symlink" testBrokenSymlink
        , testCase "system list-directory: links resolved and cycles cut" testSystemListSymlinks
        ]

testListingOnlyDenied :: Assertion
testListingOnlyDenied = withTree $ \root -> do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "list-only"
                , developerToolboxDescription = "no sandbox"
                , developerToolboxCapabilities = [DevToolListDirectory, DevToolTraverseDirectory]
                , developerToolboxActivation = Nothing
                , developerToolboxBuildCommand = Nothing
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox = Nothing
                }
    tb <- DeveloperToolbox.initializeToolbox silent desc >>= either (assertFailure . show) pure
    listed <- executeListDirectory tb (defaultListingArgs root)
    case listed of
        Left (DirectoryScopeError msg) -> assertBool (show msg) ("no file access configured" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap listingEntryCount other))
    traversed <- executeTraverseDirectory tb (defaultListingArgs root)
    case traversed of
        Left (DirectoryScopeError _) -> pure ()
        other -> assertFailure ("expected a refusal, got " <> show (fmap listingEntryCount other))

-- | A recursive host listing of a directory, cut after 10 seconds.
listRecursive :: FilePath -> IO [FileEntry]
listRecursive root = do
    r <- timeout 10000000 $ DirectoryListing.listDirectory (ListDirectoryOp root [] True False [])
    case r of
        Nothing -> assertFailure "the listing did not finish (followed a symlink cycle?)"
        Just (Left e) -> assertFailure ("listing failed: " <> show e)
        Just (Right es) -> pure es

entryOf :: [FileEntry] -> FilePath -> Maybe FileType
entryOf es p = lookup p [(fileEntryPath e, fileEntryType e) | e <- es]

testRelativeSymlink :: Assertion
testRelativeSymlink = withTree $ \root -> do
    -- Relative to the link's directory (sub/), not to the working directory.
    createDirectoryLink ".." (root </> "sub" </> "parent-link")
    createDirectoryIfMissing True (root </> "data")
    Text.writeFile (root </> "data" </> "real.txt") "hello\n"
    createDirectoryLink (".." </> "data") (root </> "sub" </> "data-link")
    createFileLink (".." </> "data" </> "real.txt") (root </> "sub" </> "file-link.txt")
    es <- listRecursive root
    -- Entries reached through a link keep the link's path.
    entryOf es (root </> "sub" </> "data-link") @?= Just Directory
    entryOf es (root </> "sub" </> "data-link" </> "real.txt") @?= Just File
    entryOf es (root </> "sub" </> "file-link.txt") @?= Just File
    lookup (root </> "sub" </> "file-link.txt") [(fileEntryPath e, fileEntrySize e) | e <- es] @?= Just (Just 6)
    -- The link to sub's parent (the root) is not followed.
    entryOf es (root </> "sub" </> "parent-link") @?= Just Symlink

testSymlinkCycle :: Assertion
testSymlinkCycle = withTree $ \root -> do
    createDirectoryLink "." (root </> "self")
    createDirectoryLink (root </> "sub") (root </> "sub" </> "again")
    createDirectoryIfMissing True (root </> "sub" </> "deep")
    createDirectoryLink (".." </> "..") (root </> "sub" </> "deep" </> "top")
    es <- listRecursive root
    entryOf es (root </> "self") @?= Just Symlink
    entryOf es (root </> "sub" </> "again") @?= Just Symlink
    entryOf es (root </> "sub" </> "deep" </> "top") @?= Just Symlink
    entryOf es (root </> "sub" </> "b.hs") @?= Just File
    assertBool "nothing listed under a cut link" (not (any (\e -> (root </> "self/") `isPrefixOfS` fileEntryPath e) es))
  where
    isPrefixOfS a b = take (length a) b == a

testBrokenSymlink :: Assertion
testBrokenSymlink = withTree $ \root -> do
    createFileLink "does-not-exist" (root </> "dangling")
    es <- listRecursive root
    entryOf es (root </> "dangling") @?= Just Symlink
    entryOf es (root </> "a.hs") @?= Just File

testSystemListSymlinks :: Assertion
testSystemListSymlinks = withTree $ \root -> do
    createDirectoryLink ".." (root </> "sub" </> "up")
    createDirectoryLink "sub" (root </> "sub-link")
    box <- ShowFileTests.showFileToolbox [Base.SystemToolListDirectory] Nothing (Just root)
    r <-
        timeout 10000000 $
            SystemTools.executeListDirectory silent box ((defaultListingArgs root){listingArgRecursive = True, listingArgMaxEntries = maxListingMaxEntries})
    case r of
        Nothing -> assertFailure "the listing did not finish (followed a symlink cycle?)"
        Just (Left e) -> assertFailure ("listing failed: " <> show e)
        Just (Right v) -> do
            let txt = Text.decodeUtf8 (BS.toStrict (Aeson.encode v))
                has p = assertBool (Text.unpack p <> " in " <> Text.unpack txt) (p `Text.isInfixOf` txt)
            has (Text.pack (root </> "sub" </> "up") <> "\\tsymlink")
            has (Text.pack (root </> "sub-link" </> "b.hs"))
-- Ignored paths: build and vendor trees
-------------------------------------------------------------------------------

ignoredTests :: TestTree
ignoredTests =
    testGroup
        "ignored paths (build and vendor trees)"
        [ testCase "git's ignored-paths output: topmost paths only, nothing when the root is ignored" testParseGitIgnored
        , testCase "a skipped path covers what is under it" testIsSkippedPath
        , testCase "in a git work tree, search-files skips what .gitignore ignores" testSearchSkipsGitignored
        , testCase "in a git work tree, a recursive listing skips what .gitignore ignores" testListSkipsGitignored
        , testCase "outside git, the default build/vendor directories are skipped" testDefaultSkipList
        , testCase "the schema declares include_ignored" testIncludeIgnoredSchema
        ]

testParseGitIgnored :: Assertion
testParseGitIgnored = do
    parseGitIgnoredOutput "dist-newstyle/\0.claude/\0.claude/x.lock\0a.log\0"
        @?= Just [".claude/", "a.log", "dist-newstyle/"]
    parseGitIgnoredOutput "" @?= Just []
    parseGitIgnoredOutput "./\0" @?= Nothing

testIsSkippedPath :: Assertion
testIsSkippedPath = do
    let skipped = ["build/", "x.log"]
    isSkippedPath skipped "/r" "/r/build" @?= True
    isSkippedPath skipped "/r" "/r/build/deep/o.hs" @?= True
    isSkippedPath skipped "/r" "/r/x.log" @?= True
    isSkippedPath skipped "/r" "/r/buildx/o.hs" @?= False
    isSkippedPath skipped "/r" "/r/src/build" @?= False
    isSkippedPath skipped "." "./build/o.hs" @?= True

-- | A git work tree: src/a.hs, build/out.hs, x.log, the last two ignored.
withGitTree :: (FilePath -> IO a) -> IO a
withGitTree action = withTempDir $ \root -> do
    callProcess "git" ["init", "-q", root]
    createDirectoryIfMissing True (root </> "src")
    createDirectoryIfMissing True (root </> "build" </> "deep")
    Text.writeFile (root </> ".gitignore") "build/\n*.log\n"
    Text.writeFile (root </> "src" </> "a.hs") "needle in source\n"
    Text.writeFile (root </> "build" </> "deep" </> "out.hs") "needle in build output\n"
    Text.writeFile (root </> "x.log") "needle in a log\n"
    action root

testSearchSkipsGitignored :: Assertion
testSearchSkipsGitignored = withGitTree $ \root -> do
    tb <- searchToolbox
    r <- search tb root "needle" defaultSearchOptions
    matchLines r @?= [Text.pack (root </> "src" </> "a.hs") <> ":1\tneedle in source"]
    searchIgnored r @?= Just (IgnoredPaths IgnoredByGitignore ["build/", "x.log"])
    case Aeson.toJSON r of
        Aeson.Object o -> case KeyMap.lookup "ignored" o of
            Just (Aeson.Object i) -> do
                KeyMap.lookup "count" i @?= Just (Aeson.Number 2)
                KeyMap.lookup "by" i @?= Just (Aeson.String ".gitignore")
            other -> assertFailure ("expected an ignored object, got " <> show other)
        other -> assertFailure (show other)
    -- include_ignored reads them too
    everything <- search tb root "needle" defaultSearchOptions{searchIncludeIgnored = True}
    searchTotalMatches everything @?= 3
    searchIgnored everything @?= Nothing
    -- naming the ignored directory searches it
    inside <- search tb (root </> "build") "needle" defaultSearchOptions
    searchTotalMatches inside @?= 1
    -- nothing matched: the hint names the ignored paths
    none <- search tb root "nothingLikeThis" defaultSearchOptions
    case searchHint none of
        Just h -> assertBool (show h) ("include_ignored=true" `Text.isInfixOf` h)
        Nothing -> assertFailure "expected a hint"
    -- the tool call reads include_ignored leniently
    case parseSearchParams (obj [("pattern", Aeson.String "x"), ("include_ignored", Aeson.String "true")]) of
        Right (_, _, o) -> searchIncludeIgnored o @?= True
        Left e -> assertFailure (show e)

testListSkipsGitignored :: Assertion
testListSkipsGitignored = withGitTree $ \root -> do
    tb <- mkToolbox [DevToolListDirectory, DevToolTraverseDirectory] AlwaysAllow
    let paths r = map fileEntryPath (listingEntries r)
    listed <- executeListDirectory tb ((defaultListingArgs root){listingArgRecursive = True})
    case listed of
        Right r -> do
            paths r @?= [root </> "src", root </> "src" </> "a.hs"]
            fmap ignoredPaths (listingIgnored r) @?= Just ["build/", "x.log"]
        Left e -> assertFailure (show e)
    o <-
        runTool tb (obj [("capability", Aeson.String "list-directory"), ("path", Aeson.String (Text.pack root)), ("recursive", Aeson.Bool True)])
            >>= listingJson
    assertBool (show o) (KeyMap.member "ignored" o)
    -- include_ignored lists them; one level shows build/ as a line, no 'ignored'
    withIgnored <- executeListDirectory tb ((defaultListingArgs root){listingArgRecursive = True, listingArgIncludeIgnored = True})
    fmap (length . listingEntries) withIgnored @?= Right 6
    oneLevel <- executeListDirectory tb (defaultListingArgs root)
    fmap paths oneLevel @?= Right [root </> "build", root </> "src", root </> "x.log"]
    fmap listingIgnored oneLevel @?= Right Nothing
    -- traverse-directory too
    traversed <- runTool tb (obj [("capability", Aeson.String "traverse-directory"), ("path", Aeson.String (Text.pack root))]) >>= listingJson
    KeyMap.lookup "entryCount" traversed @?= Just (Aeson.Number 2)

testDefaultSkipList :: Assertion
testDefaultSkipList = withTempDir $ \root -> do
    createDirectoryIfMissing True (root </> "node_modules" </> "pkg")
    createDirectoryIfMissing True (root </> "src" </> "target")
    Text.writeFile (root </> "node_modules" </> "pkg" </> "index.js") "needle vendored\n"
    Text.writeFile (root </> "src" </> "target" </> "t.js") "needle built\n"
    Text.writeFile (root </> "src" </> "main.js") "needle\n"
    tb <- searchToolbox
    r <- search tb root "needle" defaultSearchOptions
    matchLines r @?= [Text.pack (root </> "src" </> "main.js") <> ":1\tneedle"]
    searchIgnored r @?= Just (IgnoredPaths IgnoredByDefaultList ["node_modules/", "src/target/"])
    everything <- search tb root "needle" defaultSearchOptions{searchIncludeIgnored = True}
    searchTotalMatches everything @?= 3

testIncludeIgnoredSchema :: Assertion
testIncludeIgnoredSchema = do
    let keysOf caps = do
            tb <- mkToolbox caps AlwaysAllow
            regs <- ToolReg.registerDeveloperTools tb >>= either (assertFailure . show) pure
            pure (concatMap (map ToolSchema.propertyKey . ToolSchema.toolDescriptionParamProperties . ToolReg.declareTool) regs)
    withSearch <- keysOf [DevToolSearchFiles]
    assertBool (show withSearch) ("include_ignored" `elem` withSearch)
    without <- keysOf [DevToolReadFileRange]
    assertBool (show without) ("include_ignored" `notElem` without)
