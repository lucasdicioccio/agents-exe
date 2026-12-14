{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the search-files capability of the DeveloperToolbox.
module DeveloperToolboxSearchTests (tests) where

import Control.Exception (bracket)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing, createFileLink, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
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
import System.Agents.Tools.DirectoryListing (ListingArgs (..), parseListingArgs)
import qualified System.Agents.Base as Base
import qualified ShowFileTests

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
    parseListingArgs (obj []) @?= Right (ListingArgs "." False False [])
    parseListingArgs
        (obj [("path", Aeson.String "docs"), ("recursive", Aeson.String "true"), ("include_hidden", Aeson.Bool True), ("name_patterns", Aeson.String "*.md")])
        @?= Right (ListingArgs "docs" True True ["*.md"])
    parseListingArgs (obj [("path", Aeson.String "src"), ("name_patterns", Aeson.toJSON ["*.hs" :: Text, "*.md"])])
        @?= Right (ListingArgs "src" False False ["*.hs", "*.md"])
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
            let paths = [p | Aeson.Object e <- listingEntries r, Just (Aeson.String p) <- [KeyMap.lookup "path" e]]
            paths @?= [Text.pack (root </> "a.hs"), Text.pack (root </> "sub" </> "b.hs")]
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
    listed <- executeListDirectory tb root False False []
    case listed of
        Left (DirectoryScopeError msg) -> assertBool (show msg) ("no file access configured" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap listingEntryCount other))
    searched <- executeSearchFiles silent tb root "x" defaultSearchOptions
    case searched of
        Left (FileAccessDeniedError _ msg) -> assertBool (show msg) ("no file access configured" `Text.isInfixOf` msg)
        other -> assertFailure ("expected a refusal, got " <> show (fmap searchMatches other))
    -- A sandbox that allows some paths names the refused one instead.
    narrow <- mkToolbox [DevToolListDirectory] (DirectoryRecursive (root </> "sub"))
    outside <- executeListDirectory narrow (root </> ".hidden") False False []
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
