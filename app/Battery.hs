{-# LANGUAGE OverloadedStrings #-}

-- | Batteries widget: how much is left in the battery of a laptop and in
-- those of the mice, keyboards, headphones and controllers that say so,
-- Bluetooth ones included. UPower knows them all; it is asked through its
-- own @upower@ command. Where the processor says how much power it is
-- drawing, that is listed too, as it changes.
module Battery
    ( Battery
    , Charge (..)
    , Power (..)
    , batteryLoop
    , batteryLines
    , batterySize
    , renderBattery
    , parseBatteries
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Data.Char (isDigit, toUpper)
import Data.IORef
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import GHC.Clock (getMonotonicTime)
import GI.Cairo.Render
import Numeric (showFFloat)
import System.Directory (listDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Draw
import Theme

data Battery = Battery
    { baName :: Text
    , baOwn :: Bool
    -- ^ The battery the computer itself runs on, not that of a device.
    , baPercent :: Maybe Double
    -- ^ From 0 to 100; nothing for a device that only says "low" or "high".
    , baLevel :: Text
    -- ^ That word, for those devices.
    , baCharging :: Bool
    , baDetail :: Text
    -- ^ What else there is to say: the time left, or what kind of device.
    }
    deriving (Eq, Show)

-- | What the processor is drawing right now.
data Power = Power
    { poWatts :: Double
    , poPast :: [Double]
    -- ^ The last readings, this one included, the oldest first.
    , poProfile :: Text
    -- ^ The power profile of the computer ("balanced"), if it has them.
    }
    deriving (Eq, Show)

-- | What the card shows: the batteries, or why they cannot be known, and
-- the power of the processor where it can be read.
data Charge = Charge
    { chBatteries :: Either String [Battery]
    , chPower :: Maybe Power
    }

-- Data ----------------------------------------------------------------------

-- | Asks UPower every half a minute and hands @publish@ the batteries there
-- are, or why they cannot be known. Where the power of the processor can be
-- read, it is read every two seconds and handed over with them.
batteryLoop :: (Charge -> IO ()) -> IO ()
batteryLoop publish = do
    sensor <- powerSensor
    let go :: Int -> Either String [Battery] -> [Double] -> IO ()
        go tick known past = do
            batteries <- if tick == 0 then askUPower else pure known
            (power, past') <- case sensor of
                Nothing -> pure (Nothing, [])
                Just readWatts -> do
                    reading <- readWatts
                    profile <- either (const "") T.strip <$> readText "/sys/firmware/acpi/platform_profile"
                    pure $ case reading of
                        Just watts ->
                            let kept = drop (length past + 1 - pastKept) past <> [watts]
                             in (Just (Power watts kept profile), kept)
                        Nothing -> (Nothing, past)
            publish (Charge batteries power)
            case sensor of
                Just _ -> threadDelay 2000000 >> go ((tick + 1) `mod` 15) batteries past'
                Nothing -> threadDelay 30000000 >> go 0 batteries past'
    go 0 (Right []) []

-- | How many readings of the power are kept for its little chart.
pastKept :: Int
pastKept = 30

askUPower :: IO (Either String [Battery])
askUPower = do
    -- In English whatever the language of the system: the answer is read.
    vars <- getEnvironment
    result <- try (readCreateProcessWithExitCode (proc "upower" ["-d"]){env = Just (("LC_ALL", "C") : filter ((/= "LC_ALL") . fst) vars)} "")
    pure $ case result of
        Left (_ :: IOException) -> Left "upower is not installed"
        Right (ExitSuccess, out, _) -> Right (parseBatteries (T.pack out))
        Right _ -> Left "No answer from UPower"

readText :: FilePath -> IO (Either IOException Text)
readText = try . T.readFile

{- | Something to ask for the watts the processor draws, if this computer
says so to anyone who asks:

* an AMD processor with graphics does, through the sensor of its graphics:
  the power of the whole package ("PPT"), in microwatts;
* an Intel one counts the energy it has used, in microjoules, though most
  systems let only root read the count. The power is how much it grew.
-}
powerSensor :: IO (Maybe (IO (Maybe Double)))
powerSensor = do
    sensors <- either (const []) id <$> (try (listDirectory hwmon) :: IO (Either IOException [FilePath]))
    labelled <- mapM (\d -> (,) d . either (const "") T.strip <$> readText (hwmon <> d <> "/power1_label")) sensors
    counted <- readText counter
    case (listToMaybe [d | (d, "PPT") <- labelled], counted) of
        (Just d, _) -> pure . Just $ fmap (/ 1e6) . number <$> readText (hwmon <> d <> "/power1_input")
        (Nothing, Right _) -> do
            before <- newIORef Nothing
            range <- number <$> readText "/sys/class/powercap/intel-rapl:0/max_energy_range_uj"
            pure . Just $ do
                now <- getMonotonicTime
                energy <- number <$> readText counter
                previous <- readIORef before
                writeIORef before ((,) now <$> energy)
                pure $ case (previous, energy) of
                    (Just (then', was), Just is)
                        | now > then' ->
                            -- The count starts again from zero when it reaches its top.
                            let grown = if is >= was then is - was else is - was + fromMaybe 0 range
                             in Just (grown / 1e6 / (now - then'))
                    _ -> Nothing
        _ -> pure Nothing
  where
    hwmon = "/sys/class/hwmon/"
    counter = "/sys/class/powercap/intel-rapl:0/energy_uj"
    number :: Either IOException Text -> Maybe Double
    number = either (const Nothing) (readMaybe . T.unpack . T.strip)

{- | The batteries in what @upower -d@ prints: a block for each device, with
a line for each thing known about it and one that says what it is.

> Device: /org/freedesktop/UPower/devices/mouse_dev_D4_...
>   model:                MX Master 3
>   power supply:         no
>   mouse
>     present:             yes
>     state:               discharging
>     percentage:          55%

The computer's own first, then the devices by name.
-}
parseBatteries :: Text -> [Battery]
parseBatteries = sortOn (\b -> (not (baOwn b), T.toLower (baName b))) . mapMaybe battery . blocks . T.lines
  where
    -- Each block starts at its "Device:" line; what is before the first is
    -- dropped, and so is the summary of the daemon at the end.
    blocks ls = case dropWhile (not . T.isPrefixOf "Device:") ls of
        [] -> []
        first : rest ->
            let (mine, others) = break (\l -> T.isPrefixOf "Device:" l || T.isPrefixOf "Daemon:" l) rest
             in (first : mine) : blocks others
    battery ls = do
        let pairs = [(T.strip key, T.strip (T.drop 1 value)) | l <- drop 1 ls, (key, value) <- [T.breakOn ":" l], not (T.null value)]
            -- The one line with no colon says what it is: battery, mouse...
            kind = fromMaybe "" (lookup True [(True, T.strip l) | l <- drop 1 ls, not (T.null (T.strip l)), not (T.isInfixOf ":" l)])
            get key = fromMaybe "" (lookup key pairs)
            own = kind == "battery" && get "power supply" == "yes"
            -- "55%", or "55% (should be ignored)" when only the word counts.
            percent
                | T.isInfixOf "ignored" (get "percentage") = Nothing
                | otherwise = readMaybe (T.unpack (T.takeWhile (\c -> isDigit c || c == '.') (get "percentage")))
            level = if get "battery-level" `elem` ["", "none", "unknown"] then "" else get "battery-level"
            state = get "state"
            -- What goes in or out of the battery: "12.4 W"; nothing when it rests.
            rate = case T.words (get "energy-rate") of
                [n, "W"] | Just watts <- (readMaybe (T.unpack n) :: Maybe Double), watts >= 0.05 -> T.pack (showFFloat (Just 1) watts " W · ")
                _ -> ""
            left = duration (get "time to empty")
            full = duration (get "time to full")
            detail
                | not own = T.replace "-" " " kind
                | state == "charging" && not (T.null full) = rate <> full <> " to full"
                | state == "charging" = rate <> "charging"
                | state == "fully-charged" = "full"
                | state == "discharging" && not (T.null left) = rate <> left <> " left"
                | state == "pending-charge" = "not charging"
                | otherwise = ""
        -- The whole of the batteries as one, which UPower makes up, and the
        -- plug in the wall are not batteries; nor is one that is not there.
        when (T.isSuffixOf "DisplayDevice" (T.concat (take 1 ls)) || kind `elem` ["", "line-power"]) Nothing
        when (get "present" == "no" || (percent == Nothing && T.null level)) Nothing
        Just
            Battery
                { baName = if own then "Battery" else if T.null (get "model") then capital (T.replace "-" " " kind) else get "model"
                , baOwn = own
                , baPercent = max 0 . min 100 <$> percent
                , baLevel = level
                , baCharging = state == "charging"
                , baDetail = detail
                }
    capital t = maybe t (\(c, rest) -> T.cons (toUpper c) rest) (T.uncons t)
    -- "3.4 hours" as "3 h 24 min", "45.2 minutes" as "45 min".
    duration t = case T.words t of
        [number, unit]
            | Just n <- (readMaybe (T.unpack number) :: Maybe Double) ->
                let minutes = round (n * perUnit unit) :: Int
                 in if minutes >= 60
                        then T.pack (show (minutes `div` 60) <> " h " <> show (minutes `mod` 60) <> " min")
                        else T.pack (show (max 1 minutes) <> " min")
        _ -> ""
    perUnit unit
        | "hour" `T.isPrefixOf` unit = 60
        | "day" `T.isPrefixOf` unit = 1440
        | "second" `T.isPrefixOf` unit = 1 / 60
        | otherwise = 1 :: Double

-- Drawing -------------------------------------------------------------------

rowH :: Double
rowH = 26

-- | How many lines the card takes: one for each battery and one for the
-- power of the processor, or one to say there is nothing.
batteryLines :: Maybe Charge -> Int
batteryLines state = case state of
    Just (Charge batteries power) -> max 1 (either (const 1) length batteries + length power)
    Nothing -> 1

-- | The card is as tall as what it lists.
batterySize :: Double -> Int -> (Double, Double)
batterySize gap n = (cardWidth, fitHeight gap (48 + rowH * fromIntegral (max 1 n)))

renderBattery :: Theme -> Double -> Maybe Charge -> Render ()
renderBattery th gap state = do
    let (w, h) = batterySize gap (batteryLines state)
        pad = 18
        note s = do
            dim th
            pangoLine th pad 44 (w - 2 * pad) 13 False s
        -- The computer's own battery, the power it draws, then the devices.
        listed = case state of
            Just (Charge (Right batteries) power) ->
                let (own, devices) = span baOwn batteries
                 in map Left own <> map Right (maybe [] pure power) <> map Left devices
            Just (Charge (Left _) power) -> map Right (maybe [] pure power)
            Nothing -> []
        -- A row of the card: a picture, a name, a detail and an amount.
        row y picture name detail amount = do
            _ <- picture (Rect pad (y + 6) 22 11)
            font th FontWeightBold 12
            ink th
            rightAligned (w - pad) (y + 16) amount
            -- The detail before the amount, and the name in what is left.
            font th FontWeightNormal 11
            amountSize <- textExtents amount
            detailSize <- textExtents (T.unpack detail)
            let taken = max 46 (textExtentsXadvance amountSize + 10)
            dim th
            rightAligned (w - pad - taken) (y + 16) (T.unpack detail)
            ink th
            pangoLine th (pad + 32) (y + 3) (w - 2 * pad - 32 - taken - textExtentsXadvance detailSize - 8) 13 False name
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText ("Batteries" :: String)
    case state of
        Nothing -> note "Loading…"
        Just (Charge (Left problem) Nothing) -> note (T.pack problem)
        Just (Charge (Right []) Nothing) -> note "No batteries here"
        _ -> do
            -- The rows spread a little over the height there is.
            let pitch = min (rowH * 1.3) ((h - 48) / fromIntegral (max 1 (length listed)))
            forM_ (zip [0 :: Int ..] listed) $ \(i, item) -> do
                let y = 40 + (pitch - rowH) / 2 + pitch * fromIntegral i
                case item of
                    Right power ->
                        row y (\at -> trace th at (poPast power)) "Processor" (T.replace "-" " " (poProfile power)) (showFFloat (Just 1) (poWatts power) " W")
                    Left b -> do
                        let amount = case baPercent b of
                                Just p -> show (round p :: Int) <> "%"
                                Nothing -> T.unpack (baLevel b)
                            -- How full the picture is, where only a word is known.
                            filled = case baPercent b of
                                Just p -> p / 100
                                Nothing -> fromMaybe 0.5 (lookup (baLevel b) [("critical", 0.05), ("low", 0.2), ("normal", 0.55), ("high", 0.8), ("full", 1)])
                        row y (\at -> cell th at filled (baCharging b)) (baName b) (baDetail b) amount

-- | The last readings of the power as a little chart, the newest at the
-- right; its top is the highest of them, and never less than 5 W.
trace :: Theme -> Rect -> [Double] -> Render ()
trace th (Rect x y w h) past = do
    let top = max 5 (maximum (0 : past))
        step = w / fromIntegral (pastKept - 1)
        points = [(x + w - step * fromIntegral i, y + h - h * max 0 (min 1 (v / top))) | (i, v) <- zip [0 :: Int ..] (reverse past)]
    track th
    setLineWidth 1
    moveTo x (y + h + 0.5)
    lineTo (x + w) (y + h + 0.5)
    stroke
    rgba (accentColor th) 1
    setLineWidth 1.3
    newPath
    forM_ (zip [0 :: Int ..] points) $ \(i, (px, py)) -> (if i == 0 then moveTo else lineTo) px py
    stroke

-- | The picture of a battery, as full as it is: green, then yellow when it
-- runs low and red when it is nearly empty; with a bolt while it charges.
cell :: Theme -> Rect -> Double -> Bool -> Render ()
cell th (Rect x y w h) filled charging = do
    track th
    setLineWidth 1.2
    roundRect (Rect (x + 0.6) (y + 0.6) (w - 1.2) (h - 1.2)) 2.5
    stroke
    roundRect (Rect (x + w + 0.8) (y + h / 2 - 2) 1.8 4) 0.8
    fill
    rgba (if filled <= 0.15 then critColor th else if filled <= 0.3 then warnColor th else okColor th) 1
    roundRect (Rect (x + 2.4) (y + 2.4) (max 1.5 ((w - 4.8) * max 0 (min 1 filled))) (h - 4.8)) 1
    fill
    when charging $ do
        let cx = x + w / 2
            cy = y + h / 2
            bolt = [(1.5, -6), (-3, 0.8), (-0.3, 0.8), (-1.5, 6), (3, -0.8), (0.3, -0.8)]
        newPath
        forM_ (zip [0 :: Int ..] bolt) $ \(i, (dx, dy)) -> (if i == 0 then moveTo else lineTo) (cx + dx) (cy + dy)
        closePath
        ink th
        fillPreserve
        setLineWidth 0.6
        track th
        stroke
