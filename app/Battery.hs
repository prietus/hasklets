{-# LANGUAGE OverloadedStrings #-}

-- | Batteries widget: how much is left in the battery of a laptop and in
-- those of the mice, keyboards, headphones and controllers that say so,
-- Bluetooth ones included. UPower knows them all; it is asked through its
-- own @upower@ command.
module Battery
    ( Battery
    , batteryLoop
    , batteryLines
    , batterySize
    , renderBattery
    , parseBatteries
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM_, forever, when)
import Data.Char (isDigit, toUpper)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GI.Cairo.Render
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

-- Data ----------------------------------------------------------------------

-- | Asks UPower every half a minute and hands @publish@ the batteries there
-- are, or why they cannot be known.
batteryLoop :: (Either String [Battery] -> IO ()) -> IO ()
batteryLoop publish = forever $ do
    -- In English whatever the language of the system: the answer is read.
    vars <- getEnvironment
    result <- try (readCreateProcessWithExitCode (proc "upower" ["-d"]){env = Just (("LC_ALL", "C") : filter ((/= "LC_ALL") . fst) vars)} "")
    publish $ case result of
        Left (_ :: IOException) -> Left "upower is not installed"
        Right (ExitSuccess, out, _) -> Right (parseBatteries (T.pack out))
        Right _ -> Left "No answer from UPower"
    threadDelay 30000000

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
            left = duration (get "time to empty")
            full = duration (get "time to full")
            detail
                | not own = T.replace "-" " " kind
                | state == "charging" && not (T.null full) = full <> " to full"
                | state == "charging" = "charging"
                | state == "fully-charged" = "full"
                | state == "discharging" && not (T.null left) = left <> " left"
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

-- | How many lines the card takes: one for each battery, or one to say
-- there is none.
batteryLines :: Maybe (Either String [Battery]) -> Int
batteryLines state = case state of
    Just (Right batteries) -> max 1 (length batteries)
    _ -> 1

-- | The card is as tall as the batteries it lists.
batterySize :: Double -> Int -> (Double, Double)
batterySize gap n = (cardWidth, fitHeight gap (48 + rowH * fromIntegral (max 1 n)))

renderBattery :: Theme -> Double -> Maybe (Either String [Battery]) -> Render ()
renderBattery th gap state = do
    let (w, h) = batterySize gap (batteryLines state)
        pad = 18
        note s = do
            dim th
            pangoLine th pad 44 (w - 2 * pad) 13 False s
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText ("Batteries" :: String)
    case state of
        Nothing -> note "Loading…"
        Just (Left problem) -> note (T.pack problem)
        Just (Right []) -> note "No batteries here"
        Just (Right batteries) -> do
            -- The rows spread a little over the height there is.
            let pitch = min (rowH * 1.3) ((h - 48) / fromIntegral (length batteries))
            forM_ (zip [0 :: Int ..] batteries) $ \(i, b) -> do
                let y = 40 + (pitch - rowH) / 2 + pitch * fromIntegral i
                    amount = case baPercent b of
                        Just p -> show (round p :: Int) <> "%"
                        Nothing -> T.unpack (baLevel b)
                    -- How full the picture is, where only a word is known.
                    filled = case baPercent b of
                        Just p -> p / 100
                        Nothing -> fromMaybe 0.5 (lookup (baLevel b) [("critical", 0.05), ("low", 0.2), ("normal", 0.55), ("high", 0.8), ("full", 1)])
                cell th (Rect pad (y + 6) 22 11) filled (baCharging b)
                font th FontWeightBold 12
                ink th
                rightAligned (w - pad) (y + 16) amount
                -- The detail before the amount, and the name in what is left.
                font th FontWeightNormal 11
                detail <- textExtents (T.unpack (baDetail b))
                dim th
                rightAligned (w - pad - 46) (y + 16) (T.unpack (baDetail b))
                ink th
                pangoLine th (pad + 32) (y + 3) (w - 2 * pad - 32 - 46 - textExtentsXadvance detail - 8) 13 False (baName b)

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
