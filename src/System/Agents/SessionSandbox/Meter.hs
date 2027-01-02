{- | What a session's container and its snapshots cost, as counted and not yet
reported to its budget: one meter for each session that holds a sandbox of its
own, kept by the sandbox store apart from the record.

Time is counted by what the backend says of the container (when it started and
when it ended), up to 'mtCounted', which only moves forward. So it does not
matter who looks, how often, or whether a server ran meanwhile: two servers, or
one before and one after a restart, never count a second twice.

What is counted leaves the meter in a 'Batch', which has its idempotency key
from before it is first sent until buckette has answered.
-}
module System.Agents.SessionSandbox.Meter (
    Payer (..),
    Meter (..),
    Batch (..),
    newMeter,
    observed,
    withDisk,
    ended,
    seal,
    unseal,
    cleared,
    owesNothing,
    encodeMeter,
    decodeMeter,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isNothing)
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEnc
import Data.Time (UTCTime, diffUTCTime)

import System.Agents.SessionSandbox.Backend (InstanceRan (..))

-- | Who pays, and how it is told. Never a key.
data Payer = Payer
    { pyBucket :: Text
    , pyClass :: Maybe Text
    , pySeconds :: Maybe Text
    -- ^ The dimension of the container's seconds, when they are counted.
    , pyDisk :: Maybe Text
    -- ^ The dimension of the snapshots' gigabyte-hours, when they are counted.
    , pyBrought :: Bool
    -- ^ The budget is one a session brought, whose key only its servers' memory has.
    , pyMetadata :: Aeson.Object
    }
    deriving (Show, Eq)

instance ToJSON Payer where
    toJSON p =
        Aeson.object $
            ["bucket" .= p.pyBucket, "brought" .= p.pyBrought, "metadata" .= p.pyMetadata]
                <> catMaybes [("class" .=) <$> p.pyClass, ("seconds" .=) <$> p.pySeconds, ("disk" .=) <$> p.pyDisk]

instance FromJSON Payer where
    parseJSON = Aeson.withObject "Payer" $ \o ->
        Payer <$> o .: "bucket" <*> o .:? "class" <*> o .:? "seconds" <*> o .:? "disk" <*> o .: "brought" <*> o .: "metadata"

-- | One report: the same key, amounts and metadata each time it is sent.
data Batch = Batch
    { baKey :: Text
    , baBucket :: Text
    , baClass :: Maybe Text
    , baBrought :: Bool
    -- ^ As 'pyBrought'.
    , baAmounts :: Map Text Double
    , baMetadata :: Aeson.Object
    , baSeconds :: Double
    , baGbHours :: Double
    , baSince :: UTCTime
    }
    deriving (Show, Eq)

instance ToJSON Batch where
    toJSON b =
        Aeson.object
            [ "key" .= b.baKey
            , "bucket" .= b.baBucket
            , "class" .= b.baClass
            , "brought" .= b.baBrought
            , "amounts" .= b.baAmounts
            , "metadata" .= b.baMetadata
            , "seconds" .= b.baSeconds
            , "gbHours" .= b.baGbHours
            , "since" .= b.baSince
            ]

instance FromJSON Batch where
    parseJSON = Aeson.withObject "Batch" $ \o ->
        Batch <$> o .: "key" <*> o .: "bucket" <*> o .:? "class" <*> o .: "brought" <*> o .: "amounts" <*> o .: "metadata" <*> o .: "seconds" <*> o .: "gbHours" <*> o .: "since"

data Meter = Meter
    { mtHost :: Text
    -- ^ The host of the container; only its servers can look at it.
    , mtPayer :: Payer
    , mtInstance :: Maybe Text
    -- ^ The container that was last seen to run or to have run.
    , mtRunning :: Bool
    , mtCounted :: UTCTime
    -- ^ No time of a container before this is counted (again).
    , mtSeconds :: Double
    -- ^ Counted, and in no report yet.
    , mtDiskBytes :: Integer
    -- ^ What the snapshots take since 'mtDiskSince'.
    , mtDiskSince :: UTCTime
    , mtGbHours :: Double
    -- ^ As 'mtSeconds'.
    , mtBatch :: Maybe Batch
    -- ^ The report that is being sent, or whose answer did not come.
    , mtReported :: UTCTime
    -- ^ The last time buckette took a report; at first, when the meter began.
    , mtOver :: Bool
    -- ^ Nothing more is counted: what is left is reported, then the meter goes.
    }
    deriving (Show, Eq)

instance ToJSON Meter where
    toJSON m =
        Aeson.object $
            [ "host" .= m.mtHost
            , "payer" .= m.mtPayer
            , "running" .= m.mtRunning
            , "counted" .= m.mtCounted
            , "seconds" .= m.mtSeconds
            , "diskBytes" .= m.mtDiskBytes
            , "diskSince" .= m.mtDiskSince
            , "gbHours" .= m.mtGbHours
            , "reported" .= m.mtReported
            ]
                <> catMaybes [("instance" .=) <$> m.mtInstance, ("batch" .=) <$> m.mtBatch]
                <> ["over" .= True | m.mtOver]

instance FromJSON Meter where
    parseJSON = Aeson.withObject "Meter" $ \o ->
        Meter
            <$> o .: "host"
            <*> o .: "payer"
            <*> o .:? "instance"
            <*> o .: "running"
            <*> o .: "counted"
            <*> o .: "seconds"
            <*> o .: "diskBytes"
            <*> o .: "diskSince"
            <*> o .: "gbHours"
            <*> o .:? "batch"
            <*> o .: "reported"
            <*> o .:? "over" .!= False

encodeMeter :: Meter -> Text
encodeMeter = TextEnc.decodeUtf8 . LBS.toStrict . Aeson.encode

decodeMeter :: Text -> Maybe Meter
decodeMeter = Aeson.decodeStrict' . TextEnc.encodeUtf8

-- | Nothing before the given time is counted.
newMeter :: Text -> Payer -> UTCTime -> Meter
newMeter host payer from = Meter host payer Nothing False from 0 0 from 0 Nothing from False

between :: UTCTime -> UTCTime -> Double
between from to = max 0 (realToFrac (diffUTCTime to from))

{- | Count the time of a container up to now, or to its end. One that is gone
was counted up to the last look, and nobody knows how long it ran after that.
-}
observed :: UTCTime -> Text -> InstanceRan -> Meter -> Meter
observed now name ran m = case ran of
    RanSince started -> (upTo started now){mtInstance = Just name, mtRunning = True}
    RanUntil started end -> (upTo started end){mtRunning = False}
    RanNever -> m{mtRunning = False}
    RanUnknown -> m
  where
    upTo started end =
        m
            { mtCounted = max m.mtCounted end
            , mtSeconds = m.mtSeconds + (if isNothing m.mtPayer.pySeconds then 0 else between (max started m.mtCounted) end)
            }

{- | Count the snapshots' gigabyte-hours up to now, and what they take from now
on, when that is known. A gigabyte is 10^9 bytes.
-}
withDisk :: UTCTime -> Maybe Integer -> Meter -> Meter
withDisk now level m =
    m
        { mtGbHours = m.mtGbHours + fromIntegral m.mtDiskBytes / 1e9 * between m.mtDiskSince now / 3600
        , mtDiskSince = max m.mtDiskSince now
        , mtDiskBytes = if isNothing m.mtPayer.pyDisk then 0 else maybe m.mtDiskBytes (max 0) level
        }

-- | The container and the snapshots are gone, or are not counted any more.
ended :: UTCTime -> Meter -> Meter
ended now m = (withDisk now (Just 0) m){mtRunning = False, mtInstance = Nothing, mtOver = True}

{- | Put what was counted in a report, unless one is still there. Of the
dimensions, only those the bucket has (when that is known); the use of the
others is dropped. Amounts are rounded down, and the rest is for the next one.
-}
seal :: Text -> Text -> UTCTime -> (Text -> Bool) -> Meter -> Meter
seal key bucket now known m0
    | Just _ <- m0.mtBatch = m0
    | Map.null amounts = m
    | otherwise =
        m
            { mtBatch = Just (Batch key bucket m.mtPayer.pyClass m.mtPayer.pyBrought amounts m.mtPayer.pyMetadata seconds gbHours now)
            , mtSeconds = m.mtSeconds - seconds
            , mtGbHours = m.mtGbHours - gbHours
            }
  where
    counts = maybe False known
    m =
        m0
            { mtSeconds = if counts m0.mtPayer.pySeconds then m0.mtSeconds else 0
            , mtGbHours = if counts m0.mtPayer.pyDisk then m0.mtGbHours else 0
            }
    seconds = downTo 1e3 m.mtSeconds
    gbHours = downTo 1e6 m.mtGbHours
    amounts = Map.fromListWith (+) (catMaybes [part m.mtPayer.pySeconds seconds, part m.mtPayer.pyDisk gbHours])
    part dim v = if v > 0 then (\d -> (d, v)) <$> dim else Nothing
    downTo :: Double -> Double -> Double
    downTo unit v = fromIntegral (floor (v * unit) :: Integer) / unit

-- | The report of this key was not taken, for certain: its use is counted with the next one.
unseal :: Text -> Meter -> Meter
unseal key m = case m.mtBatch of
    Just b | b.baKey == key -> m{mtBatch = Nothing, mtSeconds = m.mtSeconds + b.baSeconds, mtGbHours = m.mtGbHours + b.baGbHours}
    _ -> m

-- | The report of this key is done with.
cleared :: UTCTime -> Text -> Meter -> Meter
cleared now key m = case m.mtBatch of
    Just b | b.baKey == key -> m{mtBatch = Nothing, mtReported = now}
    _ -> m

-- | Whether everything that makes a report is in one that was taken.
owesNothing :: Meter -> Bool
owesNothing m = isNothing m.mtBatch && m.mtSeconds < 1e-3 && m.mtGbHours < 1e-6
