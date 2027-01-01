{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The system toolbox's @show-file@ capability (feature 5da12415): the
tool @show_file(path, caption?)@ presents a file to the user. The file is
stored in the session for the web UI, and the model is told a short line
about it, not given the bytes.
-}
module ShowFileTests (tests, showFileToolbox) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.Base as Base
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Media.Types
import System.Agents.Session.Base
import System.Agents.Session.Compat (callResultToUserToolResponse)
import System.Agents.Session.OpenAI (buildOpenAIPayload)
import System.Agents.Session.Step (appendMailToLastToolResult, partsMedia)
import System.Agents.SessionSandbox.Files (FileContent (..))
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerSystemTools)
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Base (ConversationId (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Base (CallResult (..))
import qualified System.Agents.Tools.Base as ToolBase
import System.Agents.Tools.Context (mkMinimalContext)
import Data.UUID (nil)
import qualified System.Agents.Tools.SystemToolbox as SystemTools

tests :: TestTree
tests =
    testGroup
        "show-file: presenting a file to the user"
        [ testGroup
            "the tool"
            [ testCase "an image from the file sandbox: its media, name, size and caption" imageTest
            , testCase "a text file (.tramaj) is text/plain; a CSV is text/csv" textTest
            , testCase "over the cap: an error result" overCapTest
            , testCase "a missing path: an error result" missingTest
            , testCase "outside the file sandbox: refused" deniedTest
            , testCase "a session with a sandbox: read through the sandbox hook, not the host" hookTest
            , testCase "registration: show_file is its own tool; system_info only with other capabilities" registrationTest
            ]
        , testGroup
            "the session and the LLM payload"
            [ testCase "stored as a presented part, which round-trips through JSON" storeTest
            , testCase "a presented image goes to the model as a short text, not image_url" payloadTest
            , testCase "opted in: a raster image also goes as image_url, an SVG never" optInTest
            , testCase "mail folded into the result keeps the presented part" mailTest
            , testCase "a late (background) result does not attach the bytes" lateTest
            , testCase "the capability and its option parse from JSON" configTest
            ]
        ]

-------------------------------------------------------------------------------

showFileToolbox :: [Base.SystemToolCapability] -> Maybe Bool -> Maybe FilePath -> IO SystemTools.Toolbox
showFileToolbox caps toModel allowDir =
    either fail pure
        =<< SystemTools.initializeToolbox
            silent
            Base.SystemToolboxDescription
                { Base.systemToolboxName = "ui"
                , Base.systemToolboxDescription = "talk to the user"
                , Base.systemToolboxCapabilities = caps
                , Base.systemToolboxEnvVarFilter = Nothing
                , Base.systemToolboxActivation = Nothing
                , Base.systemToolboxSessionIntrospectionScope = Nothing
                , Base.systemToolboxSessionIntrospectionMaxResults = Nothing
                , Base.systemToolboxSessionIntrospectionIncludeToolOutputs = Nothing
                , Base.systemToolboxFileSandbox =
                    fmap
                        (\d -> Base.InlineFileSandbox (Base.FileSandboxConfig (DirectoryRecursive d) Nothing (Just "show")))
                        allowDir
                , Base.systemToolboxCommandFilter = Nothing
                , Base.systemToolboxCommandTimeoutSeconds = Nothing
                , Base.systemToolboxMaxCommandTimeoutSeconds = Nothing
                , Base.systemToolboxShowFileToModel = toModel
                }

pngBytes :: BS.ByteString
pngBytes = BS.pack ([0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A] <> replicate 3000 0xAB)

-- | A temporary directory with a file in it, and a toolbox allowed to read it.
withFile :: FilePath -> BS.ByteString -> Maybe Bool -> (SystemTools.Toolbox -> FilePath -> IO a) -> IO a
withFile name bytes toModel k =
    withSystemTempDirectory "show-file" $ \dir -> do
        BS.writeFile (dir </> name) bytes
        box <- showFileToolbox [Base.SystemToolShowFile] toModel (Just dir)
        k box (dir </> name)

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\e -> assertFailure ("expected a result, got " <> show e)) pure

imageTest :: Assertion
imageTest = withFile "plot.png" pngBytes Nothing $ \box path -> do
    p <- expectRight =<< SystemTools.executeShowFile box Nothing path (Just "  Weekly totals ")
    p.presentedMedia.mediaMimeType @?= "image/png"
    p.presentedMedia.mediaFilename @?= Just "plot.png"
    Base64.decode (Text.encodeUtf8 p.presentedMedia.mediaBase64Data) @?= Right pngBytes
    p.presentedSize @?= BS.length pngBytes
    p.presentedPath @?= Text.pack path
    p.presentedCaption @?= Just "Weekly totals"
    p.presentedToModel @?= False
    presentedModelText p @?= "[shown to the user: plot.png (3 KB, image/png), caption: Weekly totals]"

textTest :: Assertion
textTest = do
    withFile "agent.tramaj" "@a=import(\"agents\", {}).vals\n" Nothing $ \box path -> do
        p <- expectRight =<< SystemTools.executeShowFile box Nothing path Nothing
        p.presentedMedia.mediaMimeType @?= "text/plain"
        p.presentedCaption @?= Nothing
    withFile "t.csv" "a,b\n1,2\n" Nothing $ \box path -> do
        p <- expectRight =<< SystemTools.executeShowFile box Nothing path (Just "   ")
        p.presentedMedia.mediaMimeType @?= "text/csv"
        p.presentedCaption @?= Nothing

overCapTest :: Assertion
overCapTest = withFile "big.txt" (BS.replicate 2000 0x61) Nothing $ \box path ->
    SystemTools.executeShowFileWith 1000 box Nothing path Nothing >>= \r -> case r of
        Left (SystemTools.FileTooLargeError _ 1000) -> pure ()
        other -> assertFailure ("expected too large, got " <> either show (const "a file") other)

missingTest :: Assertion
missingTest = withFile "here.txt" "x" Nothing $ \box path -> do
    let gone = path <> ".gone"
    SystemTools.executeShowFile box Nothing gone Nothing >>= \r -> case r of
        Left (SystemTools.FileNotFoundError p) -> p @?= gone
        Left (SystemTools.FileAccessDeniedError _ _) -> pure () -- canonicalization of a missing file may refuse it first
        other -> assertFailure ("expected not found, got " <> either show (const "a file") other)
    -- through the tool: an error result, not an exception
    r <- runShowFile box (Aeson.object ["path" Aeson..= gone])
    assertBool "an error result" (isSystemError r)
    r' <- runShowFile box (Aeson.object [])
    assertBool "no path: an error result" (isSystemError r')

deniedTest :: Assertion
deniedTest =
    withSystemTempDirectory "show-file-denied" $ \other ->
        withFile "ok.txt" "x" Nothing $ \box _ -> do
            BS.writeFile (other </> "secret.txt") "no"
            SystemTools.executeShowFile box Nothing (other </> "secret.txt") Nothing >>= \r -> case r of
                Left (SystemTools.FileAccessDeniedError _ _) -> pure ()
                other' -> assertFailure ("expected denied, got " <> either show (const "a file") other')
            -- no sandbox configured: deny-all
            box' <- showFileToolbox [Base.SystemToolShowFile] Nothing Nothing
            SystemTools.executeShowFile box' Nothing (other </> "secret.txt") Nothing >>= \r -> case r of
                Left (SystemTools.FileAccessDeniedError _ _) -> pure ()
                other' -> assertFailure ("expected denied, got " <> either show (const "a file") other')

-- | A hook standing for a session sandbox that holds one file.
stubHook :: Bool -> SessionSandboxHook
stubHook active =
    SessionSandboxHook
        { sshActive = pure active
        , sshWrap = \_ -> pure (Left "unused")
        , sshExec = \_ -> pure (Left "unused")
        , sshStatus = pure Nothing
        , sshSnapshot = \_ -> pure (Left "unused")
        , sshReadFile = \path ->
            pure $
                if path == "out/chart.svg"
                    then Right (FileContent "chart.svg" "image/svg+xml" "<svg xmlns='http://www.w3.org/2000/svg'/>")
                    else Left "no such file or directory in the sandbox"
        }

hookTest :: Assertion
hookTest = do
    -- no file sandbox at all: only the session sandbox can serve it
    box <- showFileToolbox [Base.SystemToolShowFile] Nothing Nothing
    p <- expectRight =<< SystemTools.executeShowFile box (Just (stubHook True)) "out/chart.svg" Nothing
    p.presentedMedia.mediaMimeType @?= "image/svg+xml"
    p.presentedMedia.mediaFilename @?= Just "chart.svg"
    SystemTools.executeShowFile box (Just (stubHook True)) "nope" Nothing >>= \r -> case r of
        Left (SystemTools.SystemInfoError e) -> assertBool (Text.unpack e) ("no such file" `Text.isInfixOf` e)
        other -> assertFailure ("expected an error, got " <> either show (const "a file") other)
    -- a hook whose session has no sandbox now: the host, within the file sandbox (deny-all here)
    SystemTools.executeShowFile box (Just (stubHook False)) "out/chart.svg" Nothing >>= \r -> case r of
        Left (SystemTools.FileAccessDeniedError _ _) -> pure ()
        other -> assertFailure ("expected denied, got " <> either show (const "a file") other)

registrationTest :: Assertion
registrationTest = do
    only <- showFileToolbox [Base.SystemToolShowFile] Nothing Nothing
    names only >>= (@?= ["system_ui_show_file"])
    both <- showFileToolbox [Base.SystemToolDate, Base.SystemToolShowFile] Nothing Nothing
    names both >>= (@?= ["system_ui_system_info", "system_ui_show_file"])
    none <- showFileToolbox [Base.SystemToolDate] Nothing Nothing
    names none >>= (@?= ["system_ui_system_info"])
  where
    names box = either fail (pure . map (\r -> getToolName r.declareTool.toolDescriptionName)) =<< registerSystemTools box

runShowFile :: SystemTools.Toolbox -> Aeson.Value -> IO (CallResult ())
runShowFile box args = do
    regs <- either fail pure =<< registerSystemTools box
    case [r | r <- regs, getToolName r.declareTool.toolDescriptionName == "system_ui_show_file"] of
        [reg] -> ToolBase.toolRun reg.innerTool silent ctx args
        _ -> assertFailure "no show_file tool"
  where
    ctx = mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> fail "no portal")

isSystemError :: CallResult a -> Bool
isSystemError r = case r of
    SystemToolError _ _ -> True
    _ -> False

-------------------------------------------------------------------------------

presented :: Text -> BS.ByteString -> Bool -> PresentedFile
presented mime bytes toModel =
    PresentedFile
        { presentedMedia = MediaAttachment mime (Text.decodeUtf8 (Base64.encode bytes)) (Just "plot.png")
        , presentedPath = "/work/plot.png"
        , presentedSize = BS.length bytes
        , presentedCaption = Just "the plot"
        , presentedToModel = toModel
        }

storeTest :: Assertion
storeTest = do
    let p = presented "image/png" pngBytes False
        stored = callResultToUserToolResponse () (PresentedFileResult () p)
    stored @?= MixedResponse [PresentedPart p]
    Aeson.eitherDecode (Aeson.encode stored) @?= Right stored
    let p' = p{presentedToModel = True, presentedCaption = Nothing}
    Aeson.eitherDecode (Aeson.encode (MixedResponse [PresentedPart p'])) @?= Right (MixedResponse [PresentedPart p'])

showCall :: LlmToolCall
showCall =
    LlmToolCall
        ( Aeson.object
            [ "id" Aeson..= ("call_1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("system_ui_show_file" :: Text), "arguments" Aeson..= ("{}" :: Text)]
            ]
        )

resumed :: UserToolResponse -> LlmCompletion
resumed response =
    LlmCompletion
        { completePrompt = SystemPrompt "you are a test"
        , completeTools = []
        , completeQuery = Nothing
        , completeToolResponses = [(showCall, response)]
        , completeConversationHistory =
            [ UserTurn
                (UserTurnContent (SystemPrompt "you are a test") [] (Just (UserQuery "go" [])) [(showCall, response)] [])
                Nothing
            ]
        , completeMedia = []
        , completeSessionId = Nothing
        , completeAfterFailure = False
        }

payloadText :: UserToolResponse -> Text
payloadText r = Text.decodeUtf8 (LBS.toStrict (Aeson.encode (buildOpenAIPayload "m" OpenAI.OpenAIv1 False (resumed r))))

payloadTest :: Assertion
payloadTest = do
    let p = presented "image/png" pngBytes False
        txt = payloadText (MixedResponse [PresentedPart p])
    assertBool "no image_url" (not ("image_url" `Text.isInfixOf` txt))
    assertBool "no bytes" (not (p.presentedMedia.mediaBase64Data `Text.isInfixOf` txt))
    -- a plain string, as a text tool result
    assertBool (Text.unpack txt) ("\"content\":\"[shown to the user: plot.png (3 KB, image/png), caption: the plot]\"" `Text.isInfixOf` txt)

optInTest :: Assertion
optInTest = do
    let png = presented "image/png" pngBytes True
        txt = payloadText (MixedResponse [PresentedPart png])
    assertBool "image_url when opted in" ("image_url" `Text.isInfixOf` txt)
    assertBool "and the line" ("shown to the user" `Text.isInfixOf` txt)
    let svg = presented "image/svg+xml" "<svg/>" True
        txtSvg = payloadText (MixedResponse [PresentedPart svg])
    assertBool "never an SVG" (not ("image_url" `Text.isInfixOf` txtSvg))
    let octet = presented "application/octet-stream" pngBytes True
    assertBool "never octet-stream" (not ("image_url" `Text.isInfixOf` payloadText (MixedResponse [PresentedPart octet])))
    presentedImageForModel octet @?= Nothing

mailTest :: Assertion
mailTest = do
    let p = presented "image/png" pngBytes False
    case appendMailToLastToolResult (UserQuery "[mail from x] hi" []) [MixedResponse [PresentedPart p]] of
        [MixedResponse parts] -> do
            parts @?= [PresentedPart p, TextPart "[mail from x] hi"]
            let txt = payloadText (MixedResponse parts)
            assertBool "no image_url" (not ("image_url" `Text.isInfixOf` txt))
            assertBool "the mail" ("[mail from x] hi" `Text.isInfixOf` txt)
        other -> assertFailure (show other)

lateTest :: Assertion
lateTest = do
    -- the media a late result or a mail attaches to the next user message
    let p = presented "image/png" pngBytes False
        m = MediaAttachment "image/jpeg" "AAAA" Nothing
    partsMedia [PresentedPart p, MediaPart m, TextPart "t"] @?= [m]
    partsMedia [PresentedPart p{presentedToModel = True}] @?= [p.presentedMedia]

configTest :: Assertion
configTest = do
    Aeson.eitherDecode "\"show-file\"" @?= Right Base.SystemToolShowFile
    Aeson.encode Base.SystemToolShowFile @?= "\"show-file\""
    let json = "{\"Name\":\"ui\",\"Description\":\"d\",\"Capabilities\":[\"show-file\"],\"ShowFileToModel\":true}"
    fmap Base.systemToolboxShowFileToModel (Aeson.eitherDecode json) @?= Right (Just True)
