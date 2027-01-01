{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which address an agent calls: when two are the same, what an agent
template's parts can depend on, and what a session is held to.
-}
module ModelAddressTests (tests) where

import qualified Data.Aeson as Aeson
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.Base as Base
import System.Agents.ExpectedAddress
import System.Agents.FileLoader.Template (evalTemplate, parseLibrary, standardLibraries, TemplateEnv (..))
import System.Agents.FileLoader.TemplateDepends
import System.Agents.ModelAddress
import System.Agents.Tools.Params.Types (ProcessValue (..))

tests :: TestTree
tests =
    testGroup
        "the address of an agent's model"
        [ testCase "which addresses are the same" sameTest
        , testCase "what is shown holds no credentials" shownTest
        , testCase "what may be expected" expectableTest
        , testGroup "what a template's address can depend on" (map dependsCase dependsCases)
        , testCase "a parameter that is not named changes nothing, whatever its value" agreesTest
        , testCase "what cannot be followed is said" unsureTest
        , testCase "who is held to an expected address" heldTest
        , testCase "what is stored comes back, and nothing runs on what cannot be read" storedTest
        ]

sameTest :: Assertion
sameTest = do
    let same a b = assertBool (Text.unpack (a <> " = " <> b)) (readAddress a == readAddress b && readAddress a /= Nothing)
        other a b = assertBool (Text.unpack (a <> " /= " <> b)) (readAddress a /= readAddress b)
    same "https://api.example.com/v1" "HTTPS://API.Example.com/v1"
    same "https://api.example.com/v1" "https://api.example.com:443/v1/"
    same "http://api.example.com" "http://api.example.com:80/"
    same "https://user:secret@api.example.com/v1" "https://api.example.com/v1"
    other "https://api.example.com/v1" "http://api.example.com/v1"
    other "https://api.example.com/v1" "https://api.example.com:8443/v1"
    other "https://api.example.com/v1" "https://api.example.com/V1"
    other "https://api.example.com/v1" "https://api.example.com/v1//"
    other "https://api.example.com/v1" "https://api.example.com/v1/x"
    other "https://api.example.com/v1" "https://api.example.com.evil.example/v1"
    other "https://api.example.com/v1" "https://api.example.com@evil.example/v1"
    other "http://localhost/v1" "http://127.0.0.1/v1"
    other "https://api.example.com/v1" "https://api.example.com./v1"
    readAddress "" @?= Nothing
    readAddress "not an address" @?= Nothing

shownTest :: Assertion
shownTest = do
    fmap renderAddress (readAddress "https://user:secret@API.example.com:443/v1/?key=secret#secret") @?= Just "https://api.example.com/v1"
    fmap renderAddress (readAddress "http://127.0.0.1:8000/v1") @?= Just "http://127.0.0.1:8000/v1"
    fmap renderAddress (readAddress "http://[::1]:8000/v1") @?= Just "http://[::1]:8000/v1"
    -- What is shown can be sent back.
    (parseExpectedAddress =<< maybe (Left "none") (Right . renderAddress) (readAddress "http://[::1]:8000/a%20b")) @?= maybe (Left "none") Right (readAddress "http://[::1]:8000/a%20b")

expectableTest :: Assertion
expectableTest = do
    fmap renderAddress (parseExpectedAddress "HTTPS://api.example.com/v1/") @?= Right "https://api.example.com/v1"
    mapM_
        (\t -> assertBool (Text.unpack t) (isLeft (parseExpectedAddress t)))
        ["", "api.example.com/v1", "ftp://api.example.com", "GET https://api.example.com", "https://u:p@api.example.com/v1", "https://api.example.com/v1?a=b", "https://api.example.com/v1#a", "https://api.example.com/v1 ", "https:\\\\api.example.com", "https://", "https://api.example.com:port/"]

-------------------------------------------------------------------------------
-- What a template depends on
-------------------------------------------------------------------------------

-- | A program, and what its @url@ depends on ('Left') or always is ('Right').
type DependsCase = (String, [Text], Either [Text] Text)

dependsCases :: [DependsCase]
dependsCases =
    [ ("a text used elsewhere only", ["{url: \"U\", prompt: \"Hello `$ctx.a`\"}"], Right "U")
    , ("the value itself", ["{url: $ctx.a, prompt: $ctx.b}"], Left ["a"])
    , ("joined with text", ["{url: \"http://`$ctx.a`/v1\"}"], Left ["a"])
    , ("one value that changes it", ["{url: branch(\"U\", eq($ctx.a, \"open sesame\"), \"V\")}"], Left ["a"])
    , ("both ways the same", ["{url: branch(\"U\", eq($ctx.a, \"open sesame\"), \"U\")}"], Right "U")
    , ("a table of models", ["@models={x: {url: \"U\", name: \"x\"}, y: {url: \"V\", name: \"y\"}}", "{url: lookup($models, $ctx.a, $models.x).url, prompt: $ctx.b}"], Left ["a"])
    , ("a table whose models share it", ["@models={x: {url: \"U\", name: \"x\"}, y: {url: \"U\", name: \"y\"}}", "{url: lookup($models, $ctx.a, $models.x).url, name: lookup($models, $ctx.a, $models.x).name}"], Right "U")
    , ("whether a name is in a table", ["{url: branch(\"U\", has({x: 1}, $ctx.a), \"V\")}"], Left ["a"])
    , ("a field that may be there", ["{url: lookup({url: \"U\"} <> branch({url: \"V\"}, eq($ctx.a, 1), {}), \"url\", \"W\")}"], Left ["a"])
    , ("another field that may be there", ["{url: \"U\"} <> branch({temperature: 1}, eq($ctx.a, 1), {})"], Right "U")
    , ("overridden whatever happens", ["branch({url: \"V\"}, eq($ctx.a, 1), {}) <> {url: \"U\"}"], Right "U")
    , ("through a function", ["@f=(x, y) => $y", "{url: $f($ctx.a, $ctx.b)}"], Left ["b"])
    , ("a list and its length", ["{url: branch(\"U\", lt(cardinality(filter([1, 2], (n) => eq($n, $ctx.a))), 1), \"V\")}"], Left ["a"])
    , ("a list of a known length", ["{url: branch(\"U\", eq(cardinality([$ctx.a, $ctx.b]), 2), \"V\")}"], Right "V")
    , ("a fold over a list that is given", ["{url: fold($ctx.a, \"U\", (acc, x) => branch($acc, eq($x, $ctx.b), \"V\"))}"], Left ["a", "b"])
    , ("a map over a list that is given", ["{url: str(map($ctx.a, (x) => $ctx.b))}"], Left ["a", "b"])
    , ("any and all", ["{url: branch(\"U\", and(eq($ctx.a, 1), eq($ctx.b, 1)), \"V\")}"], Left ["a", "b"])
    , ("through a library", ["@l=import(\"lib\", {name: $ctx.a, other: $ctx.b}).vals", "{url: $l.url, prompt: $l.hello}"], Right "U")
    , ("through a library's parameter", ["@l=import(\"lib\", {name: $ctx.a, other: $ctx.b}).vals", "{url: $l.hello}"], Left ["a"])
    , ("read from the context by an import", ["@l=import(\"lib\", {name: ctx(a), other: 1}).vals", "{url: $l.hello}"], Left ["a"])
    , ("annotations", ["!constraint(\"one-of\", $ctx.a, [\"x\"])", "{url: \"U\", prompt: $ctx.a}"], Right "U")
    , ("an operator's value", ["{url: $ctx.given}"], Right "G")
    , ("a name of the parameters taken for something else", ["@f=(a) => $a", "{url: $f(\"U\"), prompt: $ctx.a}"], Right "U")
    ]

given :: Map.Map Text Aeson.Value
given = Map.fromList [("given", Aeson.String "G")]

partsOf :: [Text] -> Either Unsure Part
partsOf source = do
    lib <- parsed "@url=\"U\"\n@hello=\"hello `$ctx.name`\"\nnull"
    program <- parsed (Text.unlines source)
    templateParts (Map.insert "lib" lib standardLibraries) given program
  where
    parsed = either (Left . Unsure . Text.pack) Right . parseLibrary

dependsCase :: DependsCase -> TestTree
dependsCase (name, source, expected) = testCase name $ case partsOf source >>= partAt "url" of
    Left why -> assertFailure (show why)
    Right part -> case expected of
        Left params -> partParams part @?= Right (Set.fromList params)
        Right value -> (partParams part, partValue part) @?= (Right Set.empty, Just (Aeson.String value))

-- | Changing only parameters that are not named never changes what the template evaluates to.
agreesTest :: Assertion
agreesTest = do
    lib <- either assertFailure pure (parseLibrary "@url=\"U\"\n@hello=\"hello `$ctx.name`\"\nnull")
    let evaluate source a b =
            case evalTemplate (TemplateEnv (Map.insert "lib" lib standardLibraries) (Map.map (`ProcessValue` False) (Map.union given (Map.fromList [("a", a), ("b", b)])))) (Text.unlines source) of
                Right (_, value) -> Just (urlOf value)
                Left _ -> Nothing
        urlOf value = case Aeson.fromJSON value of
            Aeson.Success fields -> Map.lookup ("url" :: Text) (fields :: Map.Map Text Aeson.Value)
            Aeson.Error _ -> Nothing
    -- One that depends on nothing is what the template really gives.
    sequence_
        [ assertEqual name (Just (Just (Aeson.String value))) got
        | (name, source, Right value) <- dependsCases
        , a <- values
        , got@(Just _) <- [evaluate source a (Aeson.String "b")]
        ]
    sequence_
        [ assertEqual (name <> ": " <> show ((a, b), (a', b'))) one other
        | (name, source, expected) <- dependsCases
        , let named = either id (const []) expected
        , a <- values
        , b <- values
        , a' <- if "a" `elem` named then [a] else values
        , b' <- if "b" `elem` named then [b] else values
        , one@(Just _) <- [evaluate source a b]
        , other@(Just _) <- [evaluate source a' b']
        ]
  where
    values = [Aeson.String "", Aeson.String "x", Aeson.String "open sesame", Aeson.Number 1, Aeson.Null, Aeson.toJSON [1 :: Int, 2]]

unsureTest :: Assertion
unsureTest = do
    assertBool "a function chosen by a value" (isLeft (partsOf ["@f=branch((x) => \"U\", eq($ctx.a, 1), (x) => \"V\")", "{url: $f(1)}"]))
    assertBool "a program that takes too long" (isLeft (partsOf (["@x0=[1, 1, 1, 1, 1, 1, 1, 1]"] <> [Text.pack ("@x" <> show n <> "=map($x" <> show (n - 1) <> ", (y) => map($x0, (z) => $y))") | n <- [1 .. 8 :: Int]] <> ["@n=map([1, 2, 3, 4, 5, 6, 7, 8], (a) => map([1, 2, 3, 4, 5, 6, 7, 8], (b) => map([1, 2, 3, 4, 5, 6, 7, 8], (c) => map([1, 2, 3, 4, 5, 6, 7, 8], (d) => map([1, 2, 3, 4, 5, 6, 7, 8], (e) => map([1, 2, 3, 4, 5, 6, 7, 8], (f) => $a))))))", "{url: \"U\"}"])))

-------------------------------------------------------------------------------
-- What a session is held to
-------------------------------------------------------------------------------

agentAt :: Text -> [(Text, Text)] -> Base.Agent
agentAt url keys = case Aeson.fromJSON (Aeson.toJSON fields) of
    Aeson.Success agent -> agent
    Aeson.Error why -> error why
  where
    fields = Map.union (Map.fromList (map (fmap Aeson.String) keys)) (Map.fromList ([("modelUrl", Aeson.String url), ("systemPrompt", Aeson.toJSON ["x" :: Text]), ("mcpServers", Aeson.toJSON ([] :: [Text]))] <> map (fmap Aeson.String) [("slug", "x"), ("apiKeyId", ""), ("flavor", "OpenAIv1"), ("modelName", "m"), ("announce", "x")]))

heldTest :: Assertion
heldTest = do
    here <- either (assertFailure . Text.unpack) pure (parseExpectedAddress "https://a.example/v1")
    let expected = expectAddress here noExpected
        refused agent = maybe False (const True) . addressRefusal agent
        root = agentAt "https://a.example/v1/" [("apiKeyId", "k")]
        held = Expected Nothing (handedDown root expected)
    refused root expected @?= False
    refused (agentAt "https://b.example/v1" [("apiKeyId", "k")]) expected @?= True
    -- The session's own agent is held to it with any key, and with an address nobody can read.
    refused (agentAt "https://b.example/v1" []) expected @?= True
    refused (agentAt "" []) expected @?= True
    -- A helper, for the same key only.
    refused (agentAt "https://b.example/v1" [("apiKeyId", "k")]) held @?= True
    refused (agentAt "https://a.example/v1" [("apiKeyId", "k")]) held @?= False
    refused (agentAt "https://b.example/v1" [("apiKeyId", "other")]) held @?= False
    refused (agentAt "https://b.example/v1" [("apiKeyParam", "k")]) held @?= False
    refused (agentAt "https://b.example/v1" []) held @?= False
    -- Through a helper with another key, to one with the first.
    let below = Expected Nothing (handedDown (agentAt "https://b.example/v1" [("apiKeyId", "other")]) held)
    refused (agentAt "https://b.example/v1" [("apiKeyId", "k")]) below @?= True
    -- An agent without a key holds no helper to its address, but the session still expects one.
    let keyless = Expected Nothing (handedDown (agentAt "https://a.example/v1" []) expected)
    (refused (agentAt "https://b.example/v1" []) keyless, isExpecting keyless) @?= (False, True)
    fmap (\r -> (r.arExpected, r.arActual)) (addressRefusal (agentAt "https://u:secret@b.example/v1?k=secret" []) expected) @?= Just ("https://a.example/v1", "https://b.example/v1")

storedTest :: Assertion
storedTest = do
    here <- either (assertFailure . Text.unpack) pure (parseExpectedAddress "https://a.example:8443/v1")
    let agent = agentAt "https://a.example:8443/v1" [("apiKeyParam", "llm_key")]
        own = expectAddress here noExpected
        helper = Expected Nothing (handedDown agent own)
    mapM_ (\e -> decodeExpected (encodeExpected e) @?= e) [noExpected, own, helper, Expected (Just here) (handedDown agent own)]
    encodeExpected noExpected @?= Nothing
    mapM_
        ( \raw -> do
            let read' = decodeExpected (Just raw)
            (isExpecting read', maybe False (const True) (addressRefusal agent read')) @?= (True, True)
            encodeExpected read' @?= Just raw
        )
        ["nonsense", "{}", "{\"own\":\"nonsense\"}", "{\"held\":[{\"key\":{\"id\":\"k\"}}]}"]
