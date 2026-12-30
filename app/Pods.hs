{-# LANGUAGE OverloadedStrings #-}

{- | AirPods and Beats: how much is left in each earbud and in their case.
They do not say it the way other Bluetooth devices do, so UPower does not
know; they broadcast it instead, every few seconds, in the Bluetooth LE
advertisements with which Apple's devices find each other. While some are
connected, the adapter listens for a few seconds every minute. BlueZ is
asked through @bluetoothctl@ and @busctl@.
-}
module Pods
    ( Pods (..)
    , podsLoop
    , readPods
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (foldM, void)
import Data.Aeson (Value (..), decodeStrict)
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (shiftR, testBit, (.&.))
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import System.Exit (ExitCode (..))
import System.IO (IOMode (..), withFile)
import System.Process
import Text.Read (readMaybe)

-- | What a pair of earbuds says: how full each part is, from 0 to 100 in
-- steps of ten, and whether it is charging; nothing for a part that does
-- not say, as the case when it is closed with no earbud in it.
data Pods = Pods
    { pdName :: Text
    , pdLeft, pdRight, pdCase :: Maybe (Double, Bool)
    }
    deriving (Eq, Show)

-- | A Bluetooth device as BlueZ knows it: one that is connected, or one
-- that was just heard while listening.
data Heard = Heard
    { heName :: Text
    , heConnected :: Bool
    , heModalias :: Text
    , heSignal :: Maybe Double
    , heApple :: [Int]
    -- ^ What it broadcasts as Apple's, byte by byte.
    }

{- | Hands @publish@ what the connected earbuds say. Whether some are
connected is looked at every few seconds, which costs nothing; once they
are, the adapter listens at once and then every minute, and what it hears
is handed over as it comes. With none connected, nothing is listened for.
-}
podsLoop :: ([Pods] -> IO ()) -> IO ()
podsLoop publish = idle
  where
    idle = do
        worn <- connected
        if null worn then threadDelay 4000000 >> idle else wearing worn (0 :: Int)
    -- What they said is kept through a time or two with nothing heard.
    wearing worn missed = do
        said <- listen worn publish
        let missed' = if null said then missed + 1 else 0
        if missed' >= 3 then publish [] else pure ()
        -- Sooner again when nothing was heard, as right after connecting.
        still <- waitFor (if null said then 8 else 54) worn
        if still then wearing worn missed' else publish [] >> idle
    -- Waits these seconds, unless the earbuds connected change meanwhile.
    waitFor :: Int -> [(Text, Int)] -> IO Bool
    waitFor left worn
        | left <= 0 = pure True
        | otherwise = do
            threadDelay 4000000
            now <- connected
            if now == worn then waitFor (left - 4) worn else pure False

-- | The earbuds made by Apple that are connected: their names and models.
connected :: IO [(Text, Int)]
connected = do
    known <- bluez
    pure [(heName d, model) | d <- known, heConnected d, Just model <- [appleModel (heModalias d)]]

{- | Listens to the advertisements for six seconds, hands @publish@ what
these earbuds say as soon as some of it is heard and again as more is, and
tells the last of it. BlueZ forgets what it heard soon after.
-}
listen :: [(Text, Int)] -> ([Pods] -> IO ()) -> IO [Pods]
listen worn publish = do
    result <- try . withFile "/dev/null" ReadWriteMode $ \nowhere -> do
        (_, _, _, scan) <-
            createProcess
                (proc "bluetoothctl" ["--timeout", "6", "scan", "le"])
                    { std_in = UseHandle nowhere
                    , std_out = UseHandle nowhere
                    , std_err = UseHandle nowhere
                    }
        let hear said wait = do
                threadDelay wait
                heard <- bluez
                case mapMaybe (\(name, model) -> readPods name model [(heSignal d, heApple d) | d <- heard]) worn of
                    [] -> pure said
                    now -> publish now >> pure now
        said <- foldM hear [] [1200000, 1500000, 2500000]
        void (waitForProcess scan)
        pure said
    pure (either (\(_ :: IOException) -> []) id result)

-- | Every device BlueZ knows of right now.
bluez :: IO [Heard]
bluez = do
    result <- try (readProcessWithExitCode "busctl" ["--system", "--json=short", "call", "org.bluez", "/", "org.freedesktop.DBus.ObjectManager", "GetManagedObjects"] "")
    pure $ case result of
        Right (ExitSuccess, out, _) | Just (Object answer) <- decodeStrict (T.encodeUtf8 (T.pack out)) -> devices answer
        Right _ -> []
        Left (_ :: IOException) -> []
  where
    -- {"data": [{path: {interface: {property: {"type": ..., "data": ...}}}}]}
    devices answer =
        [ Heard
            { heName = case (get "Alias", get "Name") of
                (Just (String alias), _) -> alias
                (_, Just (String name)) -> name
                _ -> ""
            , heConnected = get "Connected" == Just (Bool True)
            , heModalias = case get "Modalias" of
                Just (String modalias) -> modalias
                _ -> ""
            , heSignal = case get "RSSI" of
                Just (Number signal) -> Just (realToFrac signal)
                _ -> Nothing
            , heApple = case get "ManufacturerData" of
                -- By the number of the company; Apple's is 76.
                Just (Object makers) | Just (Object mine) <- KM.lookup "76" makers, Just (Array bytes) <- KM.lookup "data" mine -> [round n | Number n <- toList bytes]
                _ -> []
            }
        | Just (Array paths) <- [KM.lookup "data" answer]
        , Object objects <- toList paths
        , Object interfaces <- KM.elems objects
        , Just (Object properties) <- [KM.lookup "org.bluez.Device1" interfaces]
        , let get key = case KM.lookup key properties of
                Just (Object property) -> KM.lookup "data" property
                _ -> Nothing
        ]

-- | The model in what a device made by Apple says it is:
-- @bluetooth:v004Cp2027d242F@ is model 0x2027.
appleModel :: Text -> Maybe Int
appleModel modalias = case T.stripPrefix "bluetooth:v004Cp" modalias of
    Just rest -> readMaybe ("0x" <> T.unpack (T.take 4 rest))
    Nothing -> Nothing

{- | What the earbuds of this model say in the advertisements heard, each
with how strong it came. Each earbud broadcasts its own, and only some tell
of the case, so they are put together: for each part, what the strongest
that knows says. Others of the same model nearby cannot be told apart
but by being weaker.

> 07 19 01 27 20 73 89 94 52 ...
> |  |     |     |  |  |
> |  |     |     |  |  charging (left, right, case) and the case
> |  |     |     |  the two earbuds
> |  |     |     which of the two comes first
> |  |     the model, its low byte first
> |  25 bytes follow
> they are nearby and paired
-}
readPods :: Text -> Int -> [(Maybe Double, [Int])] -> Maybe Pods
readPods name model heard = case mapMaybe (pods . snd) (sortOn (Down . fst) heard) of
    [] -> Nothing
    said -> Just (Pods name (first pdLeft said) (first pdRight said) (first pdCase said))
  where
    first part = listToMaybe . mapMaybe part
    pods (0x07 : 0x19 : _ : low : high : status : buds : more : _)
        | high * 256 + low == model =
            let (a, b) = (buds `shiftR` 4, buds .&. 15)
                flags = more `shiftR` 4
                -- The earbud that broadcasts tells of itself first.
                swapped = not (testBit status 5)
                (left, right) = if swapped then (a, b) else (b, a)
                (leftBit, rightBit) = if swapped then (1, 0) else (0, 1)
             in Just (Pods name (level left (testBit flags leftBit)) (level right (testBit flags rightBit)) (level (more .&. 15) (testBit flags 2)))
    pods _ = Nothing
    -- In tens, from 0 to 10; anything else is "not known".
    level n charging
        | n <= 10 = Just (fromIntegral n * 10, charging)
        | otherwise = Nothing
