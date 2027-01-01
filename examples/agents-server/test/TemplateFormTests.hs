{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The New-chat template form's hint line ('templateHintSource'), run under
node: the "Tick JSON" advice shows only when some field takes typed text.

Without node on the PATH the test says so and passes.
-}
module TemplateFormTests (templateFormTests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.UI (templateHintSource)

templateFormTests :: TestTree
templateFormTests =
    testGroup
        "chat page template form"
        [ testCase "the JSON hint shows unless every field is a closed select" hintTest
        , testCase "a field says what its value decides" useTest
        ]

useTest :: Assertion
useTest =
    findExecutable "node" >>= \case
        Nothing -> hPutStrLn stderr "node is not on the PATH: what a template's field decides not checked"
        Just node -> withSystemTempDirectory "tform" $ \dir -> do
            let script = dir </> "use.js"
            ByteString.writeFile script . Text.encodeUtf8 $
                Text.unlines
                    [ templateHintSource
                    , "process.stdout.write([{used_for: ['model', 'image']}, {used_for: []}, {}].map(templateUse).join('|'));"
                    ]
            (code, out, err) <- readProcessWithExitCode node [script] ""
            assertEqual ("node ran it: " <> err) ExitSuccess code
            out @?= "Decides the container image.||"

hintTest :: Assertion
hintTest =
    findExecutable "node" >>= \case
        Nothing -> hPutStrLn stderr "node is not on the PATH: the template form's hint not checked"
        Just node -> withSystemTempDirectory "tform" $ \dir -> do
            let script = dir </> "hint.js"
                inputs = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode [ps | (_, ps, _) <- cases]))
            ByteString.writeFile script . Text.encodeUtf8 $
                Text.unlines
                    [ templateHintSource
                    , "const out = " <> inputs <> ".map(ps => templateFormHint(ps).includes('Tick JSON'));"
                    , "process.stdout.write(JSON.stringify(out));"
                    ]
            (code, out, err) <- readProcessWithExitCode node [script] ""
            assertEqual ("node ran the hint: " <> err) ExitSuccess code
            case Aeson.decode (LByteString.fromStrict (Text.encodeUtf8 (Text.pack out))) of
                Nothing -> assertFailure ("not a JSON list of booleans: " <> out)
                Just shown -> do
                    length shown @?= length cases
                    sequence_
                        [ assertEqual (Text.unpack name) expected s
                        | ((name, _, expected), s) <- zip cases (shown :: [Bool])
                        ]

closedSel, openSel, free :: Aeson.Value
closedSel = Aeson.object ["name" Aeson..= ("model" :: Text), "proposed" Aeson..= ["a" :: Text, "b"], "closed" Aeson..= True]
openSel = Aeson.object ["name" Aeson..= ("size" :: Text), "proposed" Aeson..= [1 :: Int, 2], "closed" Aeson..= False]
free = Aeson.object ["name" Aeson..= ("topic" :: Text)]

-- | (what it checks, the parameters as GET /v1/agents lists them, whether the JSON hint shows)
cases :: [(Text, [Aeson.Value], Bool)]
cases =
    [ ("every field a closed select: no JSON hint", [closedSel, closedSel], False)
    , ("one closed select alone: no JSON hint", [closedSel], False)
    , ("a closed select and free text: JSON hint", [closedSel, free], True)
    , ("a closed select and an open list: JSON hint", [closedSel, openSel], True)
    , ("only open lists: JSON hint", [openSel], True)
    , ("only free text: JSON hint", [free, free], True)
    , ("closed without a list is free text: JSON hint", [Aeson.object ["name" Aeson..= ("x" :: Text), "closed" Aeson..= True]], True)
    ]
