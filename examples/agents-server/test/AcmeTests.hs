{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @--acme-*@ options: whole servers that get their certificates from a
fake ACME server on this machine. The fake does not check signatures, but it
connects back to the server to validate each challenge, as a real one does.
-}
module AcmeTests (acmeTests, WithServer) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Exception (IOException, SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.X509 as X509
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (hHost, hLocation, status200, status201, status404, statusCode)
import qualified Network.Socket as NS
import qualified Network.TLS as TLS
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import qualified Options.Applicative as Options
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, setFileMode)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Acme.NotAJoke.Api.Challenge (Token (..))
import Acme.NotAJoke.Api.Validation (KeyAuthorization (..), keyAuthorization)
import Acme.NotAJoke.CertManagement (acmeIdentifierDigest, acmeIdentifierOID, acmeTLSALPNProtocol, createTLSALPN01Certificate, encodeCertificateChain)
import Acme.NotAJoke.KeyManagement (loadJWKFile, loadRSAKeyPEM)

import AgentsServer.Acme
import AgentsServer.Log (silentLogger)
import AgentsServer.Server (ServerOptions (..), agentsServerOptions, runServer)

{- | Runs a server with adjusted options; the action gets its port, the path
of its Unix socket (in the directory that holds all its files) and its log.
-}
type WithServer = (ServerOptions -> ServerOptions) -> (Int -> FilePath -> IO [Aeson.Value] -> Assertion) -> Assertion

acmeTests :: WithServer -> IO Int -> TestTree
acmeTests withServer freePort =
    testGroup
        "--acme-*"
        [ testCase "off unless given, all needed options required, wrong values refused" optionsTest
        , testCase "a refused configuration stops the start before anything is touched" startupTest
        , testCase "the state directory is created 0700, and refused when others can access it" stateDirTest
        , testCase "the plain HTTP application only redirects the server's domains" plainHttpTest
        , testCase "http-01: HTTPS with sign-in, a plain HTTP port that opens nothing, private keys" (http01Test withServer freePort)
        , testCase "tls-alpn-01: one certificate per domain, no plain HTTP listener" (tlsAlpn01Test withServer)
        , testCase "a refused order is logged; the server stays up and never speaks plain HTTP" (refusedTest withServer)
        , testCase "an ACME server that does not answer holds up neither the start nor the stop" (silentAcmeTest withServer)
        , testCase "a stored certificate is served again without the ACME server" (storedTest withServer)
        , testCase "an account key that cannot be read is not quoted" (corruptAccountTest withServer)
        , testCase "--acme-http-port in use: the server does not start, and says so" (portTakenTest withServer)
        ]

-------------------------------------------------------------------------------
-- Options
-------------------------------------------------------------------------------

parseFlags :: [String] -> IO AcmeFlags
parseFlags args = case Options.execParserPure Options.defaultPrefs (Options.info agentsServerOptions mempty) (["--agent-file", "agent.json"] <> args) of
    Options.Success (opts, _) -> pure opts.soAcme
    _ -> assertFailure ("agents-server refused " <> show args)

complete :: [String]
complete = ["--acme-domain", "Agents.example.com", "--acme-contact", "admin@example.com", "--acme-directory", "https://acme.example.com/directory", "--acme-state-dir", "/state"]

optionsTest :: Assertion
optionsTest = do
    parseFlags [] >>= (@?= noAcmeFlags)
    acmeConfig noAcmeFlags @?= Right Nothing
    config <- parsed complete
    NonEmpty.toList config.acDomains @?= ["agents.example.com"]
    config.acContacts @?= ["mailto:admin@example.com"]
    (config.acChallenge, config.acHttpPort, config.acPublicPort) @?= (TlsAlpn01, Nothing, 443)
    http <- parsed (complete <> ["--acme-challenge", "http-01"])
    (http.acChallenge, http.acHttpPort) @?= (Http01, Just 80)
    other <- parsed (complete <> ["--acme-http-port", "8081", "--acme-public-port", "8443"])
    (other.acHttpPort, other.acPublicPort) @?= (Just 8081, 8443)
    -- Any one of the options asks for HTTPS: each missing one is named.
    refused ["--acme-challenge", "http-01"] ["--acme-domain", "--acme-contact", "--acme-directory", "--acme-state-dir"]
    refused (drop 2 complete) ["--acme-domain"]
    refused (take 2 complete <> drop 4 complete) ["--acme-contact"]
    refused (take 4 complete <> drop 6 complete) ["--acme-directory", "letsencrypt-staging"]
    refused (take 6 complete) ["--acme-state-dir"]
    refused (complete <> ["--acme-contact", "nobody"]) ["--acme-contact", "nobody"]
    forM_ ["staging", "http://acme.example.com/directory", "ftp://acme.example.com"] $ \directory ->
        refused (take 4 complete <> ["--acme-directory", directory] <> drop 6 complete) ["--acme-directory", directory]
  where
    parsed args = (acmeConfig <$> parseFlags args) >>= either assertFailure (maybe (assertFailure "expected a configuration") pure)
    refused args parts =
        acmeConfig <$> parseFlags args >>= \case
            Left e -> forM_ parts $ \part -> assertBool (part <> " is not in: " <> e) (part `isInfixOf` e)
            Right _ -> assertFailure ("expected a refusal of " <> show args)

startupTest :: Assertion
startupTest = withSystemTempDirectory "agents-server-acme" $ \dir -> do
    base <- case Options.execParserPure Options.defaultPrefs (Options.info agentsServerOptions mempty) ["--agent-file", "/nonexistent/agent.json", "--db", dir </> "agents.db"] of
        Options.Success (opts, _) -> pure opts
        _ -> assertFailure "agents-server refused its options"
    let refused acme noTcp part =
            try (runServer base{soAcme = acme, soNoTcp = noTcp, soSocket = Just (dir </> "s.sock")} silentLogger) >>= \case
                Left (e :: IOException) -> assertBool (part <> " is not in: " <> show e) (part `isInfixOf` show e)
                Right () -> assertFailure "expected the server to refuse to start"
        flags = (acmeFlagsFor dir "https://acme.example.com/directory" TlsAlpn01 Nothing)
    refused flags{afContacts = []} False "--acme-contact"
    refused flags{afDomains = ["../elsewhere"]} False "--acme-domain"
    refused flags{afDomains = ["*.example.com"]} False "--acme-domain"
    refused flags True "--no-tcp"
    listDirectory dir >>= (@?= [])

stateDirTest :: Assertion
stateDirTest = withSystemTempDirectory "agents-server-acme" $ \dir -> do
    let state = dir </> "new" </> "acme"
    prepareStateDir state >>= (@?= Right ())
    modeOf state >>= (@?= 0o700)
    prepareStateDir state >>= (@?= Right ())
    forM_ [0o750, 0o705] $ \mode -> do
        setFileMode state mode
        refused state "chmod 700"
    writeFile (dir </> "file") ""
    refused (dir </> "file") "not a directory"
    -- The parent is a file.
    refused (dir </> "file" </> "acme") "--acme-state-dir"
  where
    refused path part =
        prepareStateDir path >>= \case
            Left e -> assertBool (part <> " is not in: " <> e) (part `isInfixOf` e)
            Right () -> assertFailure ("expected a refusal of " <> path)

plainHttpTest :: Assertion
plainHttpTest = testWithApplication (pure (plainHttpApplication ("agents.example.com" NonEmpty.:| []) 443)) $ \port -> do
    let get = plainGet port
    get "Agents.example.com:8080" "/v1/agents?x=1" >>= (@?= (308, Just "https://Agents.example.com/v1/agents?x=1"))
    get "agents.example.com" "/.well-known/acme-challenge/unknown" >>= (@?= (404, Nothing))
    get "other.example.com" "/v1/agents" >>= (@?= (404, Nothing))
    get "127.0.0.1" "/healthz" >>= (@?= (404, Nothing))

-------------------------------------------------------------------------------
-- Servers
-------------------------------------------------------------------------------

acmeFlagsFor :: FilePath -> Text -> AcmeChallenge -> Maybe Int -> AcmeFlags
acmeFlagsFor dir url challenge httpPort =
    noAcmeFlags
        { afDomains = ["agents.example.com"]
        , afContacts = ["admin@example.com"]
        , afDirectory = Just url
        , afStateDir = Just (dir </> "acme")
        , afChallenge = Just challenge
        , afHttpPort = httpPort
        }

-- | The options of the test server with ACME ones, its state next to its other files.
withFlags :: (FilePath -> AcmeFlags) -> ServerOptions -> ServerOptions
withFlags flags opts = opts{soAcme = flags (takeDirectory opts.soDatabase)}

http01Test :: WithServer -> IO Int -> Assertion
http01Test withServer freePort = withSystemTempDirectory "agents-server-acme" $ \tokensDir -> do
    let tokens = tokensDir </> "tokens.json"
    writeFile tokens "{\"tokens\": [{\"owner\": \"alice\", \"token\": \"alice-token\"}]}"
    httpPort <- freePort
    withFakeAcme (validateHttp01 httpPort) $ \fake url ->
        withServer (\o -> (withFlags (\dir -> acmeFlagsFor dir url Http01 (Just httpPort)) o){soAuthTokens = Just tokens}) $ \port sock records -> do
            let state = takeDirectory sock </> "acme"
            putMVar fake.stateDir state
            _ <- waitFor records "certificate.obtained"
            readIORef fake.outcomes >>= (@?= [("agents.example.com", Right ())])

            -- HTTPS, with the sign-in checks of the application.
            let https path headers = httpsGet port "agents.example.com" path headers
            (names, healthz) <- https "/healthz" []
            names @?= ["agents.example.com"]
            assertStatus "200" healthz
            https "/v1/agents" [] >>= assertStatus "401" . snd
            https "/v1/agents" ["Authorization: Bearer alice-token"] >>= assertStatus "200" . snd
            https "/.well-known/acme-challenge/tok-agents.example.com" [] >>= assertStatus "401" . snd

            -- The plain HTTP port redirects, with or without a token.
            forM_ ["/", "/healthz", "/v1/agents", "/openapi.json", "/mcp", "/.well-known/acme-challenge"] $ \path -> do
                (status, _) <- plainGet httpPort "agents.example.com" path
                assertBool (path <> " got " <> show status) (status `elem` [308, 404])
                plainGet httpPort "localhost" path >>= (@?= (404, Nothing))
            plainGet httpPort "agents.example.com" "/v1/agents" >>= (@?= (308, Just "https://agents.example.com/v1/agents"))
            -- The challenge is gone once the order is over.
            plainGet httpPort "agents.example.com" "/.well-known/acme-challenge/tok-agents.example.com" >>= (@?= (404, Nothing))
            refusesPlainHttp port

            modeOf state >>= (@?= 0o700)
            modeOf (state </> "agents.example.com") >>= (@?= 0o700)
            modeOf (state </> "account.jwk") >>= (@?= 0o600)
            modeOf (state </> "agents.example.com" </> "key.pem") >>= (@?= 0o600)
            noKeyIn state records

tlsAlpn01Test :: WithServer -> Assertion
tlsAlpn01Test withServer = do
    portVar <- newEmptyMVar
    withFakeAcme (validateTlsAlpn01 portVar) $ \fake url ->
        withServer (withFlags (\dir -> (acmeFlagsFor dir url TlsAlpn01 Nothing){afDomains = domains})) $ \port sock records -> do
            putMVar portVar port
            putMVar fake.stateDir (takeDirectory sock </> "acme")
            waitUntil "both certificates" ((== 2) . length . filter ((== "certificate.obtained") . textField "kind") <$> records)
            readIORef fake.outcomes >>= (@?= [(name, Right ()) | name <- domains])
            forM_ domains $ \name -> do
                (names, response) <- httpsGet port (Text.unpack name) "/healthz" []
                names @?= [Text.unpack name]
                assertStatus "200" response
            -- An unknown name gets the certificate of the first domain.
            fst <$> httpsGet port "other.example.com" "/healthz" [] >>= (@?= ["agents.example.com"])
            [started] <- filter ((== "server.started") . textField "kind") <$> records
            (field "acme" started >>= Just . field "http_port") @?= Just (Just Aeson.Null)
            noKeyIn (takeDirectory sock </> "acme") records
  where
    domains = ["agents.example.com", "www.example.com"]

refusedTest :: WithServer -> Assertion
refusedTest withServer =
    withFakeAcme (\_ _ -> pure (Left "refused on purpose")) $ \fake url ->
        withServer (withFlags (\dir -> acmeFlagsFor dir url TlsAlpn01 Nothing)) $ \port sock records -> do
            putMVar fake.stateDir (takeDirectory sock </> "acme")
            failed <- waitFor records "certificate.failed"
            assertBool ("the reason is logged: " <> show failed) ("refused on purpose" `Text.isInfixOf` textField "reason" failed)
            assertBool "the next attempt is logged" (not (Text.null (textField "next_attempt" failed)))
            try (httpsGet port "agents.example.com" "/healthz" []) >>= \case
                Left (_ :: SomeException) -> pure ()
                Right (_, response) -> assertFailure ("expected no handshake without a certificate, got " <> show response)
            refusesPlainHttp port
            overUnixSocket sock "/healthz" >>= assertStatus "200"
            refusals <- filter ((== "connection.failed") . textField "kind") <$> records
            map (textField "reason") refusals `elemOrFail` "InsecureConnectionDenied"

-- | The directory accepts connections and never answers them.
silentAcmeTest :: WithServer -> Assertion
silentAcmeTest withServer = bracket listenOnLoopback NS.close $ \sock -> do
    acmePort <- NS.socketPort sock
    let url = "http://127.0.0.1:" <> Text.pack (show acmePort) <> "/directory"
    finished <- timeout 10_000_000 $
        withServer (withFlags (\dir -> acmeFlagsFor dir url TlsAlpn01 Nothing)) $ \port unixSock records -> do
            _ <- waitFor records "certificate.requested"
            overUnixSocket unixSock "/healthz" >>= assertStatus "200"
            refusesPlainHttp port
    when (finished == Nothing) $ assertFailure "the server waited for the ACME server"

storedTest :: WithServer -> Assertion
storedTest withServer = withSystemTempDirectory "agents-server-acme" $ \dir -> do
    portVar <- newEmptyMVar
    withFakeAcme (validateTlsAlpn01 portVar) $ \fake url ->
        withServer (\o -> o{soAcme = acmeFlagsFor dir url TlsAlpn01 Nothing}) $ \port _ records -> do
            putMVar portVar port
            putMVar fake.stateDir (dir </> "acme")
            () <$ waitFor records "certificate.obtained"
    -- Nothing listens at this directory.
    withServer (\o -> o{soAcme = acmeFlagsFor dir "http://127.0.0.1:1/directory" TlsAlpn01 Nothing}) $ \port _ records -> do
        _ <- waitFor records "certificate.loaded"
        (names, response) <- httpsGet port "agents.example.com" "/healthz" []
        names @?= ["agents.example.com"]
        assertStatus "200" response
        filter ((== "certificate.requested") . textField "kind") <$> records >>= (@?= [])

corruptAccountTest :: WithServer -> Assertion
corruptAccountTest withServer = withSystemTempDirectory "agents-server-acme" $ \dir -> do
    prepareStateDir (dir </> "acme") >>= (@?= Right ())
    let account = dir </> "acme" </> "account.jwk"
    writeFile account "canary-secret"
    setFileMode account 0o644
    withServer (\o -> o{soAcme = acmeFlagsFor dir "http://127.0.0.1:1/directory" TlsAlpn01 Nothing}) $ \_ _ records -> do
        failed <- waitFor records "certificate.failed"
        assertBool (show failed) ("account.jwk" `Text.isInfixOf` textField "reason" failed)
        logged <- records
        assertBool "the file is not quoted" (not ("canary" `isInfixOf` show logged))
    -- Left as it is, but for who can read it.
    readFile account >>= (@?= "canary-secret")
    modeOf account >>= (@?= 0o600)

portTakenTest :: WithServer -> Assertion
portTakenTest withServer = bracket listenOnLoopback NS.close $ \sock -> do
    taken <- fromIntegral <$> NS.socketPort sock
    result <- try (withServer (withFlags (\dir -> acmeFlagsFor dir "http://127.0.0.1:1/directory" Http01 (Just taken))) (\_ _ _ -> assertFailure "the server started"))
    case result of
        Left (e :: SomeException) -> assertBool (displayException e) ("--acme-http-port" `isInfixOf` displayException e)
        Right () -> assertFailure "expected the server to refuse to start"

-------------------------------------------------------------------------------
-- The fake ACME server
-------------------------------------------------------------------------------

data Fake = Fake
    { stateDir :: MVar FilePath
    -- ^ Of the server under test: the fake reads the account key from it to
    -- know the expected answers, and the certificate key to self-sign.
    , outcomes :: IORef [(Text, Either String ())]
    }

-- | Validates a name, given the expected key authorization of its token.
type Validator = Text -> KeyAuthorization -> IO (Either String ())

tokenOf :: Text -> Text
tokenOf name = "tok-" <> name

withFakeAcme :: Validator -> (Fake -> Text -> IO a) -> IO a
withFakeAcme validate action = do
    fake <- Fake <$> newEmptyMVar <*> newIORef []
    finalized <- newIORef []
    testWithApplication (pure (app fake finalized)) $ \port ->
        action fake ("http://127.0.0.1:" <> Text.pack (show port) <> "/directory")
  where
    app :: Fake -> IORef [Text] -> Wai.Application
    app fake finalized req respond = do
        body <- Wai.strictRequestBody req
        done <- readIORef fake.outcomes
        isFinalized <- readIORef finalized
        let host = maybe "" TextEnc.decodeUtf8 (Wai.requestHeaderHost req)
            url path = "http://" <> host <> "/" <> path :: Text
            send status headers content = respond (Wai.responseLBS status (("Replay-Nonce", "nonce") : headers) content)
            ok = send status200 [] . Aeson.encode
            created path = send status201 [(hLocation, TextEnc.encodeUtf8 (url path))] . Aeson.encode
            identifier name = Aeson.object ["type" .= ("dns" :: Text), "value" .= name]
            statusOf name = case lookup name done of
                Nothing -> "pending" :: Text
                Just (Right ()) -> "valid"
                Just (Left _) -> "invalid"
            order name =
                Aeson.object
                    [ "status" .= orderStatus name
                    , "expires" .= expiry
                    , "identifiers" .= [identifier name]
                    , "authorizations" .= [url ("authorization/" <> name)]
                    , "finalize" .= url ("finalize/" <> name)
                    , "certificate" .= url ("certificate/" <> name)
                    ]
            orderStatus name
                | statusOf name /= "valid" = statusOf name
                | name `elem` isFinalized = "valid"
                | otherwise = "ready"
            challenge name kind =
                Aeson.object $
                    ["type" .= (kind :: Text), "url" .= url ("challenge/" <> name), "token" .= tokenOf name, "status" .= statusOf name]
                        <> ["error" .= Aeson.object ["type" .= ("urn:ietf:params:acme:error:unauthorized" :: Text), "detail" .= e] | Just (Left e) <- [lookup name done]]
        case Wai.pathInfo req of
            ["directory"] -> ok $ Aeson.object [name .= url path | (name, path) <- endpoints]
            ["nonce"] -> ok Aeson.Null
            ["account"] -> created "account/1" (Aeson.object ["status" .= ("valid" :: Text)])
            ["new-order"] | Just name <- orderedName body -> created ("order/" <> name) (order name)
            ["order", name] -> ok (order name)
            ["authorization", name] ->
                ok $ Aeson.object ["status" .= statusOf name, "identifier" .= identifier name, "expires" .= expiry, "challenges" .= map (challenge name) ["http-01", "tls-alpn-01"]]
            ["challenge", name] -> do
                state <- readMVar fake.stateDir
                Just account <- loadJWKFile (state </> "account.jwk")
                outcome <- validate name (keyAuthorization (Token (tokenOf name)) account)
                atomicModifyIORef' fake.outcomes (\xs -> (xs <> [(name, outcome)], ()))
                ok (challenge name "http-01")
            ["finalize", name] -> modifyIORef' finalized (name :) >> ok (Aeson.object ["status" .= ("processing" :: Text)])
            ["certificate", name] -> do
                state <- readMVar fake.stateDir
                Right key <- loadRSAKeyPEM (state </> Text.unpack name </> "key.pem")
                now <- getCurrentTime
                Right cert <- createTLSALPN01Certificate key (now, addUTCTime 86400 now) name (KeyAuthorization "unused")
                send status200 [] (LByteString.fromStrict (encodeCertificateChain [cert]))
            _ -> send status404 [] ""

    expiry = "2120-01-08T00:00:00Z" :: Text

    -- The payload of the JWS: {"identifiers":[{"type":"dns","value":NAME}]}
    orderedName body = do
        jws <- Aeson.decode body
        payload <- either (const Nothing) Just . Base64Url.decodeUnpadded . TextEnc.encodeUtf8 =<< Map.lookup ("payload" :: Text) jws
        Aeson.Object order <- Aeson.decodeStrict payload
        Just [identifier] <- traverse (\v -> case Aeson.fromJSON v of Aeson.Success xs -> Just (xs :: [Map.Map Text Text]); _ -> Nothing) (KeyMap.lookup "identifiers" order)
        Map.lookup "value" identifier

    endpoints :: [(Key.Key, Text)]
    endpoints = [("newNonce", "nonce"), ("newAccount", "account"), ("newOrder", "new-order"), ("keyChange", "unused"), ("revokeCert", "unused"), ("renewalInfo", "unused")]

validateHttp01 :: Int -> Validator
validateHttp01 port name (KeyAuthorization expected) = do
    response <- plainRequest port (Text.unpack name) ("/.well-known/acme-challenge/" <> Text.unpack (tokenOf name))
    pure $
        if Http.responseBody response == LByteString.fromStrict (TextEnc.encodeUtf8 expected)
            then Right ()
            else Left ("got " <> show response)

validateTlsAlpn01 :: MVar Int -> Validator
validateTlsAlpn01 portVar name expected = do
    port <- readMVar portVar
    result <- try (withTls port (Text.unpack name) [acmeTLSALPNProtocol] (const TLS.getNegotiatedProtocol))
    pure $ case result of
        Left (e :: SomeException) -> Left (displayException e)
        Right (certs, protocol)
            | protocol /= Just acmeTLSALPNProtocol -> Left ("got the protocol " <> show protocol)
            | map certNames certs /= [[Text.unpack name]] -> Left ("got a certificate for " <> show (map certNames certs))
            | not (any proves certs) -> Left "the certificate does not prove the key authorization"
            | otherwise -> Right ()
  where
    proves cert =
        let X509.Extensions extensions = X509.certExtensions cert
         in or [acmeIdentifierDigest expected `ByteString.isSuffixOf` X509.extRawContent e | e <- concat extensions, X509.extRawOID e == acmeIdentifierOID, X509.extRawCritical e]

-------------------------------------------------------------------------------
-- Clients
-------------------------------------------------------------------------------

plainRequest :: Int -> String -> String -> IO (Http.Response LByteString.ByteString)
plainRequest port host path = do
    manager <- Http.newManager Http.defaultManagerSettings
    request <- Http.parseRequest ("http://127.0.0.1:" <> show port <> path)
    Http.httpLbs request{Http.requestHeaders = [(hHost, Char8.pack host)], Http.redirectCount = 0} manager

-- | Status and @Location@.
plainGet :: Int -> String -> String -> IO (Int, Maybe ByteString)
plainGet port host path = do
    response <- plainRequest port host path
    pure (statusCode (Http.responseStatus response), lookup hLocation (Http.responseHeaders response))

-- | The HTTPS port runs nothing over plain HTTP.
refusesPlainHttp :: Int -> Assertion
refusesPlainHttp port =
    try (plainRequest port "agents.example.com" "/healthz") >>= \case
        Left (_ :: SomeException) -> pure ()
        Right response -> do
            assertBool (show response) (statusCode (Http.responseStatus response) >= 400)
            assertBool (show response) (not ("\"ok\"" `ByteString.isInfixOf` LByteString.toStrict (Http.responseBody response)))

-- | A TLS connection to a loopback port, whatever certificate is presented.
withTls :: Int -> String -> [ByteString] -> (NS.Socket -> TLS.Context -> IO a) -> IO ([X509.Certificate], a)
withTls port name protocols action = bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \sock -> do
    seen <- newIORef []
    NS.connect sock (NS.SockAddrInet (fromIntegral port) (NS.tupleToHostAddress (127, 0, 0, 1)))
    let params =
            (TLS.defaultParamsClient name "")
                { TLS.clientHooks =
                    TLS.defaultClientHooks
                        { TLS.onServerCertificate = \_ _ _ (X509.CertificateChain chain) -> [] <$ writeIORef seen (map X509.getCertificate chain)
                        , TLS.onSuggestALPN = pure (Just protocols)
                        }
                }
    ctx <- TLS.contextNew sock params
    TLS.handshake ctx
    result <- action sock ctx
    (\certs -> (certs, result)) <$> readIORef seen

-- | The names in the certificate and the raw response.
httpsGet :: Int -> String -> ByteString -> [ByteString] -> IO ([String], ByteString)
httpsGet port name path headers = do
    (certs, response) <- withTls port name ["http/1.1"] $ \_ ctx -> do
        TLS.sendData ctx (LByteString.fromStrict (rawGet (Char8.pack name) path headers))
        receiveAll (TLS.recvData ctx)
    pure (concatMap certNames certs, response)

certNames :: X509.Certificate -> [String]
certNames cert = case X509.extensionGet (X509.certExtensions cert) of
    Just (X509.ExtSubjectAltName names) -> [name | X509.AltNameDNS name <- names]
    Nothing -> []

overUnixSocket :: FilePath -> ByteString -> IO ByteString
overUnixSocket path target = do
    manager <- Http.newManager Http.defaultManagerSettings{Http.managerRawConnection = pure (\_ _ _ -> connect)}
    request <- Http.parseRequest "http://localhost"
    response <- Http.httpLbs request{Http.path = target} manager
    pure ("HTTP/1.1 " <> Char8.pack (show (statusCode (Http.responseStatus response))))
  where
    connect = do
        sock <- NS.socket NS.AF_UNIX NS.Stream NS.defaultProtocol
        NS.connect sock (NS.SockAddrUnix path)
        Http.socketConnection sock 4096

receiveAll :: IO ByteString -> IO ByteString
receiveAll receive = do
    chunk <- receive
    if ByteString.null chunk then pure "" else (chunk <>) <$> receiveAll receive

rawGet :: ByteString -> ByteString -> [ByteString] -> ByteString
rawGet host path headers = ByteString.concat (map (<> "\r\n") (["GET " <> path <> " HTTP/1.1", "Host: " <> host, "Connection: close"] <> headers <> [""]))

listenOnLoopback :: IO NS.Socket
listenOnLoopback = do
    sock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    NS.bind sock (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    NS.listen sock 16
    pure sock

-------------------------------------------------------------------------------
-- Checks
-------------------------------------------------------------------------------

assertStatus :: ByteString -> ByteString -> Assertion
assertStatus status response =
    assertBool ("expected " <> show status <> ", got " <> show (ByteString.take 200 response)) (("HTTP/1.1 " <> status) `ByteString.isPrefixOf` response)

elemOrFail :: [Text] -> Text -> Assertion
elemOrFail found wanted = assertBool (show wanted <> " is not in " <> show found) (wanted `elem` found)

modeOf :: FilePath -> IO Int
modeOf path = fromIntegral . (accessModes .&.) . fileMode <$> getFileStatus path

field :: Text -> Aeson.Value -> Maybe Aeson.Value
field name = \case
    Aeson.Object o -> KeyMap.lookup (Key.fromText name) o
    _ -> Nothing

textField :: Text -> Aeson.Value -> Text
textField name value = case field name value of
    Just (Aeson.String txt) -> txt
    _ -> ""

waitUntil :: String -> IO Bool -> Assertion
waitUntil what condition = timeout 30_000_000 poll >>= maybe (assertFailure ("timeout, waiting for " <> what)) pure
  where
    poll = condition >>= \ok -> unless ok (threadDelay 20_000 >> poll)

waitFor :: IO [Aeson.Value] -> Text -> IO Aeson.Value
waitFor records kind = do
    let found = filter ((== kind) . textField "kind") <$> records
    result <- try (waitUntil (Text.unpack kind) (not . null <$> found))
    case result of
        Left (e :: SomeException) -> records >>= \logged -> assertFailure (displayException e <> ", got " <> show logged)
        Right () -> head' =<< found
  where
    head' = \case
        record : _ -> pure record
        [] -> assertFailure "no record"

-- | No part of a private key is in the log.
noKeyIn :: FilePath -> IO [Aeson.Value] -> Assertion
noKeyIn state records = do
    logged <- show <$> records
    pem <- readFile (state </> "agents.example.com" </> "key.pem")
    exists <- doesFileExist (state </> "account.jwk")
    assertBool "there is an account key" exists
    Just (jwk :: Map.Map Text Aeson.Value) <- Aeson.decodeFileStrict (state </> "account.jwk")
    let secrets = filter ((> 20) . length) (lines pem) <> [Text.unpack v | name <- ["d", "p", "q", "dp", "dq", "qi"], Just (Aeson.String v) <- [Map.lookup name jwk]]
    assertBool "the keys were read" (length secrets > 6)
    forM_ secrets $ \secret -> assertBool "a private key is in the log" (not (take 20 secret `isInfixOf` logged))
