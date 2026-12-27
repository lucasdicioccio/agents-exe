{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | TLS certificates the server gets and renews itself, from an ACME server
such as Let's Encrypt (the @--acme-*@ options). Without these options nothing
here runs.

With them the TCP listener speaks HTTPS only. A certificate manager (from
@acme-not-a-joke-warp@) gets one certificate per domain, stores it, renews it
and hands it to the running listener. The ACME server checks the domains with
one of:

* TLS-ALPN-01, answered by the HTTPS listener during the TLS handshake;
* HTTP-01, answered by a second, plain HTTP listener, which answers these
  challenges, redirects to HTTPS, and never runs the server's application.
-}
module AgentsServer.Acme (
    -- * Options
    AcmeFlags (..),
    noAcmeFlags,
    acmeFlags,
    AcmeConfig (..),
    AcmeChallenge (..),
    acmeConfig,

    -- * Running
    Acme,
    setupAcme,
    acmeTlsSettings,
    withAcme,
    logConnectionErrors,
    acmeStartedFields,
    acmeBaseUrl,

    -- * Parts
    prepareStateDir,
    plainHttpApplication,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, race_)
import Control.Exception (IOException, SomeAsyncException (..), SomeException, displayException, finally, fromException, onException, throwIO, try)
import Control.Monad (forM_, forever, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Pair)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (toLower)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Data.Streaming.Network (bindPortTCP)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (addUTCTime, diffUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as HttpClient
import Network.HTTP.Types (hContentType, status404)
import qualified Network.Socket as Socket
import Network.Wai (Application, pathInfo, requestHeaderHost, responseLBS)
import Network.Wai.Handler.Warp (Settings, defaultSettings, defaultShouldDisplayException, runSettingsSocket, setOnException)
import Network.Wai.Handler.WarpTLS (TLSSettings)
import Options.Applicative
import System.Directory (createDirectoryIfMissing, doesFileExist, doesPathExist, removeFile, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose)
import qualified System.Posix.Directory as Posix
import System.Posix.Files (fileAccess, fileMode, fileOwner, getFileStatus, groupModes, isDirectory, otherModes, ownerModes, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.User (getEffectiveUserID)

import Acme.NotAJoke.KeyManagement (encodeRSAKeyPEM, genRSAKey, jwkFromRSAKey, loadJWKFile)
import Acme.NotAJoke.LetsEncrypt (letsencryptv2, staging_letsencryptv2)
import Acme.NotAJoke.Wai.Http01 (ChallengeStore, http01Middleware, newChallengeStore)
import Acme.NotAJoke.Wai.TlsAlpn01 (TlsAlpn01Store, newTlsAlpn01Store, withTlsAlpn01)
import Acme.NotAJoke.Wai.WarpTLS (CertificateStore, liveTlsSettings, newCertificateStore)
import Acme.NotAJoke.Warp (redirectToHttps)
import Acme.NotAJoke.Warp.CertificateManager (
    CertificateManager,
    Event (..),
    Issuer,
    ManagerSettings (onEvent),
    Validity (notAfter),
    acmeIssuer,
    acmeTlsAlpn01Issuer,
    checkCertificates,
    defaultAcmeSettings,
    defaultManagerSettings,
    keyPath,
    newCertificateManager,
 )

import AgentsServer.Log

-------------------------------------------------------------------------------
-- Options
-------------------------------------------------------------------------------

-- | The @--acme-*@ options as given; 'acmeConfig' checks them together.
data AcmeFlags = AcmeFlags
    { afDomains :: [Text]
    , afContacts :: [Text]
    , afDirectory :: Maybe Text
    , afStateDir :: Maybe FilePath
    , afChallenge :: Maybe AcmeChallenge
    , afHttpPort :: Maybe Int
    , afPublicPort :: Maybe Int
    }
    deriving (Show, Eq)

-- | None of the options: the server gets no certificate and speaks plain HTTP.
noAcmeFlags :: AcmeFlags
noAcmeFlags = AcmeFlags [] [] Nothing Nothing Nothing Nothing Nothing

-- | How the ACME server checks that this server answers for a domain.
data AcmeChallenge
    = -- | By the HTTPS listener; the ACME server connects to port 443.
      TlsAlpn01
    | -- | By the plain HTTP listener; the ACME server connects to port 80.
      Http01
    deriving (Show, Eq)

challengeName :: AcmeChallenge -> Text
challengeName = \case
    TlsAlpn01 -> "tls-alpn-01"
    Http01 -> "http-01"

acmeFlags :: Parser AcmeFlags
acmeFlags =
    AcmeFlags
        <$> many (Text.pack <$> strOption (long "acme-domain" <> metavar "DOMAIN" <> help "Serve HTTPS on --bind/--port, with a certificate for this domain obtained and renewed from an ACME server; repeat for several (needs --acme-contact, --acme-directory and --acme-state-dir)"))
        <*> many (Text.pack <$> strOption (long "acme-contact" <> metavar "EMAIL" <> help "Contact given to the ACME server for the account; repeat for several"))
        <*> optional (Text.pack <$> strOption (long "acme-directory" <> metavar "letsencrypt|letsencrypt-staging|URL" <> help "The ACME server, by name or by the URL of its directory. No default. Using it means agreeing to its terms of service. letsencrypt-staging is for trying things out: its certificates are not trusted"))
        <*> optional (strOption (long "acme-state-dir" <> metavar "DIR" <> help "Where the account key, the private keys and the certificates are kept; created 0700, refused when others can access it"))
        <*> optional (option (eitherReader parseChallenge) (long "acme-challenge" <> metavar "tls-alpn-01|http-01" <> help "How the ACME server checks the domains: it connects to port 443 (tls-alpn-01) or to port 80 (http-01) of each domain (default: tls-alpn-01)"))
        <*> optional (option (eitherReader parsePort) (long "acme-http-port" <> metavar "PORT" <> help "Port, on --bind, of the plain HTTP listener that answers http-01 challenges and redirects to HTTPS, and does nothing else (default: 80 with http-01, no such listener with tls-alpn-01)"))
        <*> optional (option (eitherReader parsePort) (long "acme-public-port" <> metavar "PORT" <> help "Port on which clients reach the HTTPS server, named in redirects, when it is not 443 (default: 443)"))
  where
    parseChallenge raw = case map toLower raw of
        "tls-alpn-01" -> Right TlsAlpn01
        "http-01" -> Right Http01
        _ -> Left "expected tls-alpn-01 or http-01"
    parsePort raw = case reads raw of
        [(n, "")] | n > (0 :: Int) && n < 65536 -> Right n
        _ -> Left "expected a port number"

-- | The options, checked.
data AcmeConfig = AcmeConfig
    { acDomains :: NonEmpty Text
    -- ^ Lower-cased, without duplicates.
    , acContacts :: [Text]
    -- ^ URLs (@mailto:@).
    , acDirectory :: Text
    -- ^ As @acme-not-a-joke@ takes it.
    , acStateDir :: FilePath
    , acChallenge :: AcmeChallenge
    , acHttpPort :: Maybe Int
    -- ^ 'Nothing': no plain HTTP listener.
    , acPublicPort :: Int
    }
    deriving (Show, Eq)

{- | 'Nothing' without any option. As soon as one is given, the domain, the
contact, the directory and the state directory all are required: a half
configured server must not start, and above all not over plain HTTP.
-}
acmeConfig :: AcmeFlags -> Either String (Maybe AcmeConfig)
acmeConfig flags
    | flags == noAcmeFlags = Right Nothing
    | otherwise = case (flags.afDomains, flags.afDirectory, flags.afStateDir) of
        (d : ds, Just directory, Just stateDir) | null missing -> do
            contacts <- traverse contactUrl flags.afContacts
            url <- directoryUrl (Text.strip directory)
            pure . Just $
                AcmeConfig
                    { acDomains = NonEmpty.nub (NonEmpty.map (Text.toLower . Text.strip) (d :| ds))
                    , acContacts = contacts
                    , acDirectory = url
                    , acStateDir = stateDir
                    , acChallenge = challenge
                    , acHttpPort = case challenge of
                        Http01 -> Just (fromMaybe 80 flags.afHttpPort)
                        TlsAlpn01 -> flags.afHttpPort
                    , acPublicPort = fromMaybe 443 flags.afPublicPort
                    }
        _ -> Left ("the --acme-* options go together, missing: " <> Text.unpack (Text.intercalate ", " missing))
  where
    challenge = fromMaybe TlsAlpn01 flags.afChallenge
    missing =
        ["--acme-domain (a domain name that leads to this server)" | null flags.afDomains]
            <> ["--acme-contact (an email address)" | null flags.afContacts]
            <> ["--acme-directory (letsencrypt, letsencrypt-staging, or the URL of an ACME directory)" | null flags.afDirectory]
            <> ["--acme-state-dir (a directory for the keys and the certificates)" | maybe True null flags.afStateDir]

    contactUrl raw
        | "mailto:" `Text.isPrefixOf` contact && "@" `Text.isInfixOf` contact = Right contact
        | "@" `Text.isInfixOf` contact && not (Text.any (`elem` (": " :: String)) contact) = Right ("mailto:" <> contact)
        | otherwise = Left ("--acme-contact is not an email address: " <> show raw)
      where
        contact = Text.strip raw

    -- Plain http is for a test server on this machine only.
    directoryUrl = \case
        "letsencrypt" -> Right letsencryptv2
        "letsencrypt-staging" -> Right staging_letsencryptv2
        url
            | Just request <- HttpClient.parseRequest (Text.unpack url)
            , "https://" `Text.isPrefixOf` url
                || ("http://" `Text.isPrefixOf` url && HttpClient.host request `elem` ["127.0.0.1", "localhost", "[::1]", "::1"]) ->
                Right url
            | otherwise -> Left ("--acme-directory is not letsencrypt, letsencrypt-staging or an https:// URL: " <> show url)

-------------------------------------------------------------------------------
-- Running
-------------------------------------------------------------------------------

data Challenges
    = TlsAlpn01Challenges TlsAlpn01Store
    | Http01Challenges ChallengeStore

-- | What the listeners and the certificate manager share.
data Acme = Acme
    { config :: AcmeConfig
    , challenges :: Challenges
    , certificates :: CertificateStore
    , manager :: CertificateManager
    , keyFiles :: [FilePath]
    , logger :: Logger
    }

{- | Check the options and prepare the state directory; 'Nothing' without
options. Throws an 'IOError' saying what is wrong. Contacts nobody.
-}
setupAcme :: Logger -> AcmeFlags -> IO (Maybe Acme)
setupAcme logger flags =
    refuse (acmeConfig flags) >>= traverse (\config -> do
        certificates <- newCertificateStore
        let accountKey = config.acStateDir </> "account.jwk"
            acmeSettings = defaultAcmeSettings config.acDirectory accountKey config.acContacts
            managerSettings = (defaultManagerSettings config.acDomains config.acStateDir){onEvent = logEvent logger}
        (challenges, issuer) <- case config.acChallenge of
            TlsAlpn01 -> (\store -> (TlsAlpn01Challenges store, acmeTlsAlpn01Issuer acmeSettings store)) <$> newTlsAlpn01Store
            Http01 -> (\store -> (Http01Challenges store, acmeIssuer acmeSettings store)) <$> newChallengeStore
        -- Refuses names that are not host names: before they become paths.
        manager <- refuse . either (Left . ("--acme-domain: " <>)) Right =<< newCertificateManager managerSettings (withAccountKey accountKey issuer) certificates
        refuse =<< prepareStateDir config.acStateDir
        let keyFiles = map (keyPath managerSettings) (NonEmpty.toList config.acDomains)
        pure Acme{config, challenges, certificates, manager, keyFiles, logger})
  where
    refuse :: Either String a -> IO a
    refuse = either (throwIO . userError) pure

{- | TLS settings for the HTTPS listener: the managed certificates, read at
each handshake, and the answers to TLS-ALPN-01 challenges. Without a
certificate yet the handshake fails; plain HTTP is refused (the default of
warp-tls).
-}
acmeTlsSettings :: Acme -> TLSSettings
acmeTlsSettings acme = case acme.challenges of
    TlsAlpn01Challenges store -> withTlsAlpn01 store live
    Http01Challenges _ -> live
  where
    live = liveTlsSettings acme.certificates

{- | Run the HTTPS server with, for as long as it runs, the plain HTTP
listener (if any) and the certificate manager. The manager starts once the
given action returns, which must be when the HTTPS listener accepts
connections, since the ACME server may connect to it.
-}
withAcme :: Acme -> String -> IO () -> IO () -> IO ()
withAcme acme bind waitListening serve = case acme.config.acHttpPort of
    Nothing -> race_ serve certificatesLoop
    Just port -> do
        sock <- try (bindPortTCP port (fromString bind)) >>= \case
            Right sock -> pure sock
            Left (e :: IOException) ->
                throwIO . userError $
                    "cannot listen on " <> bind <> " port " <> show port <> " (--acme-http-port): " <> displayException e
        Socket.withFdSocket sock Socket.setCloseOnExecIfNeeded
        race_ serve (concurrently_ (http sock) certificatesLoop) `finally` Socket.close sock
  where
    http sock = runSettingsSocket (logConnectionErrors acme.logger defaultSettings) sock (requestLogger acme.logger plain)
    plain = challengeMiddleware (plainHttpApplication acme.config.acDomains acme.config.acPublicPort)
    challengeMiddleware = case acme.challenges of
        Http01Challenges store -> http01Middleware store
        TlsAlpn01Challenges _ -> id
    certificatesLoop = waitListening >> keepCertificates acme

{- | Log what warp would print on stderr as text (failed handshakes, plain HTTP
sent to the HTTPS port: common on a public address) as JSON lines.
-}
logConnectionErrors :: Logger -> Settings -> Settings
logConnectionErrors logger = setOnException $ \_ e ->
    -- An HTTP/2 client that hangs up is no failure (an exception of http2,
    -- which warp shows).
    when (defaultShouldDisplayException e && reason e /= "ConnectionIsClosed") $
        logLine logger "connection.failed" ["reason" .= reason e]
  where
    reason = shortReason . displayException

{- | All the plain HTTP listener does besides answering challenges: redirect
the server's own domains to HTTPS. Everything else is a 404, an unknown
challenge included (a redirect would hide why the ACME server refused it).
-}
plainHttpApplication :: NonEmpty Text -> Int -> Application
plainHttpApplication domains publicPort req respond = case pathInfo req of
    ".well-known" : "acme-challenge" : _ -> notFound
    _
        | isJust ours -> redirectToHttps publicPort req respond
        | otherwise -> notFound
  where
    ours = do
        host <- Char8.map toLower . Char8.takeWhile (/= ':') <$> requestHeaderHost req
        if host `elem` fmap TextEnc.encodeUtf8 domains then Just host else Nothing
    notFound = respond $ responseLBS status404 [(hContentType, "text/plain")] "not found\n"

{- | Get, store and renew the certificates, forever. Nothing that goes wrong
here (the ACME server, the network, the disk) stops the server: it is logged
and tried again later, while the listener keeps the certificates it has.
-}
keepCertificates :: Acme -> IO a
keepCertificates acme = forever $ do
    next <- trySync (forM_ acme.keyFiles ensureCertificateKey >> checkCertificates acme.manager) >>= \case
        Right next -> pure next
        Left e -> do
            retryAt <- addUTCTime 60 <$> getCurrentTime
            logLine acme.logger "certificate.failed" ["reason" .= shortReason (displayException e), "next_attempt" .= retryAt]
            pure retryAt
    now <- getCurrentTime
    threadDelay (ceiling (1_000_000 * max 1 (min 3600 (diffUTCTime next now))))
  where
    trySync :: IO b -> IO (Either SomeException b)
    trySync io =
        try io >>= \case
            Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
            result -> pure result

-- | Reasons hold text of the ACME server or of an exception, never a key.
logEvent :: Logger -> Event -> IO ()
logEvent logger = \case
    CertificateLoaded domain validity -> line "certificate.loaded" domain ["valid_until" .= validity.notAfter]
    StoredCertificateUnusable domain reason -> line "certificate.unusable" domain ["reason" .= shortReason reason]
    CertificateRequested domain -> line "certificate.requested" domain []
    CertificateObtained domain validity -> line "certificate.obtained" domain ["valid_until" .= validity.notAfter]
    CertificateFailed domain reason next -> line "certificate.failed" domain ["reason" .= shortReason reason, "next_attempt" .= next]
  where
    line kind domain fields = logLine logger kind (("domain" .= domain) : fields)

{- | Without the call stack GHC adds to an exception's text, and of a limited
length.
-}
shortReason :: String -> Text
shortReason = Text.strip . fst . Text.breakOn "HasCallStack backtrace:" . Text.pack . take 2000

-- | What @server.started@ says about it.
acmeStartedFields :: Acme -> [Pair]
acmeStartedFields acme =
    [ "acme"
        .= Aeson.object
            [ "domains" .= acme.config.acDomains
            , "directory" .= acme.config.acDirectory
            , "challenge" .= challengeName acme.config.acChallenge
            , "http_port" .= acme.config.acHttpPort
            ]
    ]

-- | The URL of the server, by its first domain.
acmeBaseUrl :: Acme -> Text
acmeBaseUrl acme = "https://" <> NonEmpty.head acme.config.acDomains <> port
  where
    port
        | acme.config.acPublicPort == 443 = ""
        | otherwise = ":" <> Text.pack (show acme.config.acPublicPort)

-------------------------------------------------------------------------------
-- Private files
-------------------------------------------------------------------------------

{- The certificate manager creates a missing key with the process's default
permissions, usually readable by everyone. So the keys are created here, before
it looks for them, in files that are 0600 from the start, and everything is
under a directory only the server's user can enter. -}

{- | Create the state directory (0700), or check that an existing one belongs
to this user and is closed to others.
-}
prepareStateDir :: FilePath -> IO (Either String ())
prepareStateDir dir =
    try prepare >>= \case
        Left (e :: IOException) -> pure (Left ("--acme-state-dir cannot be used: " <> displayException e))
        Right result -> pure result
  where
    prepare = do
        exists <- doesPathExist dir
        unless exists $ createPrivateDirectory dir
        status <- getFileStatus dir
        user <- getEffectiveUserID
        usable <- fileAccess dir True True True
        pure $ case () of
            _
                | not (isDirectory status) -> Left ("--acme-state-dir is not a directory: " <> dir)
                | fileOwner status /= user -> Left ("--acme-state-dir must belong to the user running the server: " <> dir)
                | fileMode status .&. (groupModes `unionFileModes` otherModes) /= 0 ->
                    Left ("--acme-state-dir holds private keys, and other users can access it: run chmod 700 " <> dir)
                | not usable -> Left ("--acme-state-dir is not readable and writable: " <> dir)
                | otherwise -> Right ()

createPrivateDirectory :: FilePath -> IO ()
createPrivateDirectory dir = do
    createDirectoryIfMissing True (takeDirectory dir)
    Posix.createDirectory dir ownerModes

-- | The private key of a certificate, @STATE_DIR/DOMAIN/key.pem@.
ensureCertificateKey :: FilePath -> IO ()
ensureCertificateKey path = do
    let dir = takeDirectory path
    exists <- doesPathExist dir
    unless exists $ createPrivateDirectory dir
    ensurePrivateFile path (encodeRSAKeyPEM <$> genRSAKey 2048)

{- | An issuer that first creates the account key if there is none. A file
that does not parse is reported here because the library's message can quote
it.
-}
withAccountKey :: FilePath -> Issuer -> Issuer
withAccountKey path issuer domain key = do
    ensurePrivateFile path (LByteString.toStrict . Aeson.encode . jwkFromRSAKey <$> genRSAKey 2048)
    loadJWKFile path >>= \case
        Just _ -> issuer domain key
        Nothing -> pure (Left ("the ACME account key cannot be read: " <> path <> " is not a JWK. Move it away to create another account"))

{- | Create the file with the generated content unless it exists, 0600 from
its creation on and under its name only once complete. An existing file is
closed to others.
-}
ensurePrivateFile :: FilePath -> IO ByteString.ByteString -> IO ()
ensurePrivateFile path generate = do
    exists <- doesFileExist path
    if exists
        then setFileMode path private
        else do
            content <- generate
            leftover <- doesPathExist partial
            when leftover $ removeFile partial
            fd <- openFd partial WriteOnly defaultFileFlags{creat = Just private, exclusive = True, cloexec = True}
            handle <- fdToHandle fd `onException` closeFd fd
            ByteString.hPut handle content `finally` hClose handle
            renameFile partial path
  where
    partial = path <> ".partial"
    private = ownerReadMode `unionFileModes` ownerWriteMode
