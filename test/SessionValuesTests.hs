{-# LANGUAGE OverloadedStrings #-}

-- | The rules for a session's values ("System.Agents.SessionValues"), without a server.
module SessionValuesTests (tests) where

import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentTree (templateEvaluate)
import System.Agents.FileLoader.Template (defaultTemplateEnv)
import System.Agents.SessionValues
import System.Agents.Tools.Params.Types (TemplateParam (..))

tests :: TestTree
tests =
    testGroup
        "session values"
        [ testCase "addresses within a pattern" addressTest
        , testCase "what is no pattern" patternTest
        , testCase "image references" imageTest
        , testCase "where a typed value counts" partsTest
        , testCase "a stand-in typed by a session is no way around" standInTest
        , testCase "only a value of the closed list is chosen" splitTest
        ]

bounded :: [Text] -> Text -> Either Text Bool
bounded patterns url = parseUrlBound patterns >>= \bound -> addressAllowed bound url

addressTest :: Assertion
addressTest = do
    let one = bounded ["https://llm.example.com/v1"]
    forM_ ["https://llm.example.com/v1", "https://llm.example.com/v1/", "https://LLM.Example.com/v1", "HTTPS://llm.example.com:443/v1/beta"] $ \url ->
        assertEqual (Text.unpack url) (Right True) (one url)
    forM_
        [ "http://llm.example.com/v1"
        , "https://llm.example.com:8443/v1"
        , "https://llm.example.com/"
        , "https://llm.example.com/v10"
        , "https://llm.example.com/V1"
        , "https://llm.example.com.evil.net/v1"
        , "https://llm.example.comevil.net/v1"
        , "https://evil.net/llm.example.com/v1"
        , "https://x.llm.example.com/v1"
        ]
        $ \url -> assertEqual (Text.unpack url) (Right False) (one url)
    forM_ odd' $ \url -> do
        assertBool (Text.unpack url) (isLeft (one url))
        assertBool (Text.unpack url <> " with any") (isLeft (bounded ["any"] url))
    bounded ["any"] "http://10.0.0.1:1234" @?= Right True
    bounded ["https://*.example.com"] "https://a.b.example.com/x" @?= Right True
    bounded ["https://*.example.com"] "https://example.com/x" @?= Right False
    bounded ["https://*.example.com"] "https://evilexample.com/x" @?= Right False
    bounded ["http://[::1]:*/v1"] "http://[::1]:8000/v1" @?= Right True
    bounded ["http://a.example", "http://b.example/v1/*"] "http://b.example/v1/x" @?= Right True
  where
    odd' =
        [ ""
        , "llm.example.com/v1"
        , "file:///etc/passwd"
        , "https://llm.example.com@evil.net/v1"
        , "https://user:pw@llm.example.com/v1"
        , "https://evil.net#llm.example.com/v1"
        , "https://llm.example.com/v1?to=evil"
        , "https://llm.example.com./v1"
        , "https://llm.example.com%2eevil.net/v1"
        , "https://llm.example.com/v1/%2e%2e/admin"
        , "https://llm.example.com/v1/../admin"
        , "https://llm.example.com\\@evil.net/v1"
        , "https://llm.example.com//v1"
        , "https://llm.example.com:/v1"
        , "https://llm.example.com:99999/v1"
        , "https://llm.example.com:443:1/v1"
        , "https:// llm.example.com/v1"
        , " https://llm.example.com/v1"
        , "https://llm.example.com/v1\r\nX: y"
        , "https://llm.ex\1072mple.com/v1"
        , "https://*.example.com/v1"
        , "https://llm..example.com/v1"
        , "https:///v1"
        ]

patternTest :: Assertion
patternTest = do
    forM_ ["", "*", "https://*", "https://*:443/v1", "https://a.*.com", "llm.example.com", "https://u@h/v1", "https://h/v1?x"] $ \p ->
        assertBool (Text.unpack p) (isLeft (parseUrlBound [p]))
    parseUrlBound ["any"] @?= Right AnyUrl
    assertBool "none given" (isLeft (parseUrlBound []))

imageTest :: Assertion
imageTest = do
    forM_ ["debian", "debian:12", "docker.io/library/debian:12-slim", "localhost:5000/team/app", "ghcr.io/a/b_c@sha256:" <> Text.replicate 64 "a"] $ \i ->
        assertEqual (Text.unpack i) Nothing (imageReferenceProblem i)
    forM_ ["", "-v", "--privileged", "dir:/etc", "dir:etc", "docker-archive:/x.tar", "docker://debian", "containers-storage:x/y", "a/../b", "a//b", "/etc", "a b", "a\n", "a@sha256:12", "a/b:c/d", "img/"] $ \i ->
        assertBool (Text.unpack i) (isJust (imageReferenceProblem i))

-- | The check of one template with one typed value, @v@.
checkWith :: SessionValueRules -> Text -> Aeson.Value -> Either [Text] Bool
checkWith rules contents value =
    either (Left . pure) (checkAgentValue sv evaluate) (evaluate values)
  where
    source = "@a=import(\"agents\", {}).vals\n@twice=(x) => \"`$x``$x`\"\n{tag: \"OpenAIAgentDescription\", contents: {" <> contents <> "}}"
    evaluate = templateEvaluate defaultTemplateEnv source
    values = Map.singleton "v" value
    sv = SessionValues rules (const True) Map.empty values source False

partsTest :: Assertion
partsTest = do
    forM_ free $ \c -> assertEqual (Text.unpack c) (Right False) (checkWith listedOnly c "x")
    forM_ refused $ \c -> case checkWith listedOnly c "x" of
        Left [why] -> assertBool (Text.unpack why) ("'v'" `Text.isInfixOf` why && "--session-values-listed" `Text.isInfixOf` why)
        other -> assertFailure (Text.unpack c <> ": " <> show other)
    -- It cannot be told what a value does that the file evaluates with only.
    assertBool "no evaluation with another value" (isLeft (checkWith listedOnly "modelName: lookup({x: {n: \"m\"}}, $ctx.v, null).n" "x"))
    let typed = listedOnly{svrModelUrls = Just AnyUrl}
    checkWith typed "modelUrl: $ctx.v, apiKeyId: \"\"" "http://a.example" @?= Right True
    assertBool "a stored key" (isLeft (checkWith typed "modelUrl: $ctx.v, apiKeyId: \"op\"" "http://a.example"))
    checkWith typed "modelUrl: \"http://a.example\", modelName: $ctx.v, apiKeyId: \"op\"" "m" @?= Right False
  where
    free =
        [ "modelName: $ctx.v"
        , "systemPrompt: [$twice($ctx.v)]"
        , "toolDirectory: \"/srv\", announce: $ctx.v"
        , "builtinToolboxes: [$a.lua-toolbox({name: \"l\", description: $ctx.v})]"
        , "extraAgents: [{slug: \"h\", path: \"h.json\", with: {p: {tag: \"Literal\", contents: $ctx.v}}}]"
        , "parameters: [{name: \"p\", default: {tag: \"Given\", contents: $ctx.v}}]"
        , "sessionSandbox: {image: \"i\", workdir: \"/`$ctx.v`\"}"
        ]
    refused =
        [ "modelUrl: $ctx.v"
        , "apiKeyId: $ctx.v"
        , "toolDirectory: $ctx.v"
        , "toolDirectory: $twice($ctx.v)"
        , "toolDirectory: \"/srv/`$ctx.v`\""
        , "fileSandboxes: {p: $a.sandbox({allow: $a.under(\"/srv\", [$ctx.v])})}"
        , "skillSources: [{path: $ctx.v}]"
        , "extraAgents: [{slug: \"h\", path: $ctx.v}]"
        , "bashToolboxes: [$a.tools-dir({path: $ctx.v})]"
        , "mcpServers: [$a.mcp({name: \"m\", executable: $ctx.v})]"
        , "mcpServers: [$a.mcp({name: \"m\", executable: \"m\", args: [$ctx.v]})]"
        , "mcpServers: [$a.mcp({name: \"m\", executable: \"m\", env: {A: {tag: \"Param\", contents: \"v\"}}})]"
        , "builtinToolboxes: [$a.developer-toolbox({name: \"d\", capabilities: [], buildCommand: $ctx.v})]"
        , "builtinToolboxes: [$a.developer-toolbox({name: \"d\", capabilities: [], sandbox: $a.sandbox({allow: [$a.dir($ctx.v)]})})]"
        , "builtinToolboxes: [$a.sqlite-toolbox({name: \"s\", versioning: $a.sqlite-read-only($ctx.v)})]"
        , "builtinToolboxes: [$a.lua-toolbox({name: \"l\", allowedHosts: [$ctx.v]})]"
        , "builtinToolboxes: [$a.system-toolbox({name: \"s\", capabilities: [$ctx.v]})]"
        , "openApiToolboxes: [{tag: \"OpenAPIServer\", contents: {baseUrl: $ctx.v}}]"
        , "parameters: [{name: \"p\", default: {tag: \"FileSystem\", contents: $ctx.v}}]"
        , "sessionSandbox: {image: $ctx.v}"
        , "sessionSandbox: {image: \"i\", net: $ctx.v}"
        , "sessionSandbox: {image: \"i\", mounts: [{host: $ctx.v, path: \"/x\"}]}"
        , "sessionSandbox: {image: \"i\", capAdd: [$ctx.v]}"
        ]

standInTest :: Assertion
standInTest =
    forM_ ["stand-in-1", "Xy", Aeson.Number 7, Aeson.Bool True, Aeson.toJSON ["Xy" :: Text], Aeson.toJSON ([] :: [Text]), Aeson.Null, ""] $ \v ->
        assertBool (show v) (isLeft (checkWith listedOnly "toolDirectory: $ctx.v, announce: \"x\"" v))

splitTest :: Assertion
splitTest = do
    let param n closed = TemplateParam n Nothing Nothing ["a", "b"] closed []
        values = Map.fromList [("in", "a"), ("old", "z"), ("open", "a")]
    splitValues [param "in" True, param "old" True, param "open" False] values
        @?= (Map.fromList [("in", "a")], Map.fromList [("old", "z"), ("open", "a")])
