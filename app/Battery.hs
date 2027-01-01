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
    , batterySize
    , renderBattery
    , parseBatteries
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (foldM_, forM_, unless, void, when)
import Data.Char (isDigit, toUpper)
import Data.IORef
import Data.List (intercalate, sortOn)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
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
import Pods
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
    , baStatus :: Text
    -- ^ What the computer's own is doing: "Charging", "On battery"...
    , baWatts :: Maybe Double
    -- ^ What goes in or out of it; nothing when it rests.
    , baEnergy :: Maybe Double
    -- ^ The watt-hours it holds now.
    , baHealth :: Maybe Double
    -- ^ How much it can still hold of what it held when new, from 0 to 100.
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
    , chFans :: [Double]
    -- ^ How fast each fan turns, in turns a minute, where they say so.
    , chPods :: [Pods]
    -- ^ The earbuds that tell of their battery their own way.
    }

-- Data ----------------------------------------------------------------------

-- | Asks UPower every half a minute and hands @publish@ the batteries there
-- are, or why they cannot be known. Where the power of the processor can be
-- read, it is read every two seconds and handed over with them, and so is
-- what the earbuds that are connected say.
batteryLoop :: (Charge -> IO ()) -> IO ()
batteryLoop publish = do
    sensor <- powerSensor
    fanSensors <- fanInputs
    -- The earbuds are listened for apart, since that takes seconds each
    -- time, and shown as soon as they say something else.
    pods <- newIORef []
    latest <- newIORef Nothing
    void . forkIO . podsLoop $ \worn -> do
        was <- atomicModifyIORef' pods (\old -> (worn, old))
        shown <- readIORef latest
        case shown of
            Just (batteries, power, fans) | was /= worn -> publish (Charge batteries power fans worn)
            _ -> pure ()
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
            fans <- catMaybes <$> mapM (fmap (either (const Nothing) (readMaybe . T.unpack . T.strip)) . readText) fanSensors
            writeIORef latest (Just (batteries, power, fans))
            worn <- readIORef pods
            publish (Charge batteries power fans worn)
            case sensor of
                Just _ -> threadDelay 2000000 >> go ((tick + 1) `mod` 15) batteries past'
                Nothing -> threadDelay 30000000 >> go 0 batteries past'
    go 0 (Right []) []

-- | How many readings of the power are kept for its little chart.
pastKept :: Int
pastKept = 30

-- | Where the speed of each fan can be read, in the sensors of the machine.
fanInputs :: IO [FilePath]
fanInputs = do
    sensors <- either (const []) id <$> (try (listDirectory hwmon) :: IO (Either IOException [FilePath]))
    files <- mapM (\d -> either (const []) (map ((hwmon <> d <> "/") <>)) <$> (try (listDirectory (hwmon <> d)) :: IO (Either IOException [FilePath]))) (sortOn id sensors)
    pure [f | f <- concat files, let name = T.pack (reverse (takeWhile (/= '/') (reverse f))), "fan" `T.isPrefixOf` name, "_input" `T.isSuffixOf` name]
  where
    hwmon = "/sys/class/hwmon/"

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
            measure key = readMaybe (T.unpack (T.takeWhile (\c -> isDigit c || c == '.') (get key))) :: Maybe Double
            -- What goes in or out of the battery; nothing when it rests.
            watts = case measure "energy-rate" of
                Just rate | rate >= 0.05 -> Just rate
                _ -> Nothing
            left = duration (get "time to empty")
            full = duration (get "time to full")
            detail
                | not own = T.replace "-" " " kind
                | state == "charging" && not (T.null full) = full <> " to full"
                | state == "discharging" && not (T.null left) = left <> " left"
                | otherwise = ""
            doing
                | not own = ""
                | otherwise = fromMaybe "" (lookup state [("charging", "Charging"), ("fully-charged", "Full"), ("discharging", "On battery"), ("pending-charge", "Not charging")])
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
                , baStatus = doing
                , baWatts = if own then watts else Nothing
                , baEnergy = if own then measure "energy" else Nothing
                , baHealth = if own then max 0 . min 100 <$> measure "capacity" else Nothing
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

-- | What the card is made of, from top to bottom: the computer's own
-- battery, large; the power the processor draws; the devices, a line each;
-- and the earbuds, with their two sides and their case.
data Block
    = -- | With its figures under it, or without them where room is short.
      Own Bool Battery
    | Drawn Power
    | Fans [Double]
    | Devices [Battery]
    | Earbuds Pods

cardBlocks :: Maybe Charge -> [Block]
cardBlocks state = case state of
    Just (Charge (Right batteries) power fans worn) ->
        let (mine, devices) = span baOwn batteries
         in map (Own True) mine <> processor power <> blown fans <> [Devices devices | not (null devices)] <> map Earbuds worn
    Just (Charge (Left _) power fans worn) -> processor power <> blown fans <> map Earbuds worn
    Nothing -> []
  where
    processor = maybe [] (pure . Drawn)
    blown fans = [Fans fans | not (null fans)]

blockH :: Block -> Double
blockH block = case block of
    Own detailed b -> if detailed && not (null (figures b)) then 92 else 46
    Drawn _ -> 60
    Devices devices -> rowH * fromIntegral (length devices)
    Earbuds _ -> 44
    Fans _ -> 24

rowH, blockGap, top :: Double
rowH = 26
blockGap = 10
-- Where the blocks start, under the title.
top = 40

-- | What the blocks take, before the height is rounded up to the grid; with
-- none of them, a line that says so.
natural :: [Block] -> Double
natural bs = case bs of
    [] -> 48 + rowH
    _ -> top + sum (map blockH bs) + blockGap * fromIntegral (length bs - 1) + 10

{- | The card is as tall as what it shows, or as many units of the grid as
it is told to be (0 for the first): then it does not move the cards under it
when earbuds or a mouse come and go.
-}
batterySize :: Double -> Int -> Maybe Charge -> (Double, Double)
batterySize gap units state
    | units > 0 = (cardWidth, gridHeight gap units)
    | otherwise = (cardWidth, fitHeight gap (natural (cardBlocks state)))

-- | The blocks that fit in a card this tall: where they do not all fit, the
-- computer's own battery loses its figures, and then the last ones are left out.
fitted :: Double -> [Block] -> [Block]
fitted h bs = case filter ((<= h + 0.01) . natural) attempts of
    fits : _ -> fits
    [] -> take 1 brief
  where
    brief = [case block of Own _ b -> Own False b; _ -> block | block <- bs]
    -- The fans go before anything that has a battery.
    fanless = [block | block <- brief, not (isFans block)]
    isFans block = case block of Fans _ -> True; _ -> False
    attempts = bs : brief : [take n fanless | n <- [length fanless, length fanless - 1 .. 1]]

renderBattery :: Theme -> Double -> Int -> Maybe Charge -> Render ()
renderBattery th gap units state = do
    let (w, h) = batterySize gap units state
        pad = 18
        inner = w - 2 * pad
        bs = fitted h (cardBlocks state)
        -- The height left over goes between the blocks, in equal parts.
        spare = max 0 (h - natural bs) / fromIntegral (length bs + 1)
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText ("Batteries" :: String)
    when (null bs) $ do
        dim th
        pangoLine th pad 44 inner 13 False $ case state of
            Nothing -> "Loading…"
            Just (Charge (Left problem) _ _ _) -> T.pack problem
            Just _ -> "No batteries here"
    let draw y block = do
            case block of
                Own detailed b -> drawOwn th (Rect pad y inner (blockH block)) detailed b
                Drawn power -> drawPower th (Rect pad y inner (blockH block)) power
                Devices devices -> forM_ (zip [0 :: Int ..] devices) $ \(i, b) ->
                    device th pad (y + rowH * fromIntegral i) inner b
                Earbuds worn -> earbuds th pad y inner worn
                Fans fans -> cooling th pad y inner fans
            pure (y + blockH block + blockGap + spare)
    foldM_ draw (top + spare) bs

-- | How full the picture of a battery is, where only a word is known too.
fullness :: Battery -> Double
fullness b = case baPercent b of
    Just p -> p / 100
    Nothing -> fromMaybe 0.5 (lookup (baLevel b) [("critical", 0.05), ("low", 0.2), ("normal", 0.55), ("high", 0.8), ("full", 1)])

-- | Green, then yellow when it runs low and red when it is nearly empty.
chargeColor :: Theme -> Double -> RGB
chargeColor th filled
    | filled <= 0.15 = critColor th
    | filled <= 0.3 = warnColor th
    | otherwise = okColor th

-- | The figures under the computer's own battery, those that are known.
figures :: Battery -> [(String, String)]
figures b =
    catMaybes
        [ (,) "Power" . (\v -> showFFloat (Just 1) v " W") <$> baWatts b
        , (,) "Energy" . (\v -> showFFloat (Just 1) v " Wh") <$> baEnergy b
        , (,) "Health" . (\v -> show (round v :: Int) <> "%") <$> baHealth b
        ]

-- | The computer's own battery: a large picture of it, how much is left,
-- what it is doing and for how long, and its figures in tiles.
drawOwn :: Theme -> Rect -> Bool -> Battery -> Render ()
drawOwn th (Rect x y w _) detailed b = do
    let filled = fullness b
        cellW = 70
        tx = x + cellW + 18
    bigCell th (Rect x (y + 2) cellW 40) filled (baCharging b)
    -- How much is left.
    if filled <= 0.15 then rgba (critColor th) 1 else ink th
    amountEnd <- case baPercent b of
        Just p -> do
            let number = show (round p :: Int)
            font th FontWeightBold 28
            moveTo tx (y + 32)
            showText number
            size <- textExtents number
            font th FontWeightNormal 13
            dim th
            moveTo (tx + textExtentsXadvance size + 3) (y + 32)
            showText ("%" :: String)
            sign <- textExtents ("%" :: String)
            pure (tx + textExtentsXadvance size + 3 + textExtentsXadvance sign)
        Nothing -> do
            font th FontWeightBold 16
            moveTo tx (y + 28)
            showText (T.unpack (baLevel b))
            size <- textExtents (T.unpack (baLevel b))
            pure (tx + textExtentsXadvance size)
    -- What it is doing, and the time it has left or takes to fill; where
    -- that does not fit, the time alone, since what it is doing says the rest.
    let alone = T.null (baDetail b)
        long = T.unpack (baDetail b)
        short = T.unpack (fromMaybe (baDetail b) (listToMaybe (mapMaybe (`T.stripSuffix` baDetail b) [" to full", " left"])))
    font th FontWeightBold 12
    ink th
    rightAligned (x + w) (y + if alone then 27 else 19) (T.unpack (baStatus b))
    unless alone $ do
        font th FontWeightNormal 11
        dim th
        size <- textExtents long
        rightAligned (x + w) (y + 36) (if textExtentsXadvance size <= x + w - amountEnd - 10 then long else short)
    -- The figures, sharing the width.
    let shown = if detailed then figures b else []
        between = 8
        tileW = (w - between * fromIntegral (length shown - 1)) / fromIntegral (length shown)
    forM_ (zip [0 :: Int ..] shown) $ \(i, (label, value)) -> do
        let tileX = x + (tileW + between) * fromIntegral i
            tileY = y + 52
        roundRect (Rect tileX tileY tileW 40) (tileRadius th)
        setColor (tileFill th)
        fill
        font th FontWeightNormal 10
        dim th
        moveTo (tileX + 10) (tileY + 16)
        showText label
        font th FontWeightBold 12
        ink th
        moveTo (tileX + 10) (tileY + 32)
        showText value

-- | The power of the processor: a tile with the watts and the power
-- profile, and the last readings as a chart.
drawPower :: Theme -> Rect -> Power -> Render ()
drawPower th r@(Rect x y w h) power = do
    roundRect r (tileRadius th)
    setColor (tileFill th)
    fill
    font th FontWeightNormal 12
    dim th
    moveTo (x + 10) (y + 20)
    showText ("Processor" :: String)
    let number = showFFloat (Just 1) (poWatts power) ""
    font th FontWeightBold 17
    rgba (accentColor th) 1
    moveTo (x + 10) (y + 45)
    showText number
    size <- textExtents number
    font th FontWeightNormal 11
    moveTo (x + 10 + textExtentsXadvance size + 3) (y + 45)
    showText ("W" :: String)
    font th FontWeightNormal 10
    dim th
    rightAligned (x + w - 10) (y + 18) (T.unpack (T.replace "-" " " (poProfile power)))
    chart th (Rect (x + 92) (y + 26) (w - 102) (h - 35)) (poPast power)

-- | The last readings of the power, the newest at the right, as the charts
-- of the theme are; its top is the highest of them, and never less than 5 W.
chart :: Theme -> Rect -> [Double] -> Render ()
chart th (Rect x y w h) past = do
    let accent@(r, g, b) = accentColor th
        peak = max 5 (maximum (0 : past))
        slot = w / fromIntegral pastKept
        start = x + w - slot * fromIntegral (length past)
        bottom = y + h
        py v = bottom - h * max 0 (min 1 (v / peak))
        points = [(start + slot * (fromIntegral i + 0.5), py v) | (i, v) <- zip [0 :: Int ..] past]
    track th
    setLineWidth 1
    newPath
    moveTo x (bottom + 0.5)
    lineTo (x + w) (bottom + 0.5)
    stroke
    case sparkStyle th of
        Bars -> do
            rgba accent 0.9
            forM_ points $ \(px, pyv) -> do
                let barTop = min (bottom - 1) pyv
                rectangle (px - slot * 0.3) barTop (slot * 0.6) (bottom - barTop)
                fill
        Area -> unless (length points < 2) $ do
            newPath
            moveTo (fst (head points)) bottom
            forM_ points (uncurry lineTo)
            lineTo (fst (last points)) bottom
            closePath
            withLinearPattern 0 y 0 bottom $ \pat -> do
                patternAddColorStopRGBA pat 0 r g b 0.32
                patternAddColorStopRGBA pat 1 r g b 0.02
                setSource pat
                fill
            newPath
            forM_ (zip [0 :: Int ..] points) $ \(i, (px, pyv)) -> (if i == 0 then moveTo else lineTo) px pyv
            rgba accent 1
            setLineWidth 1.5
            setLineJoin LineJoinRound
            setLineCap LineCapRound
            stroke

-- | A device: a picture of its battery, its name, what it is and how much
-- is left.
device :: Theme -> Double -> Double -> Double -> Battery -> Render ()
device th x y w b = do
    let amount = case baPercent b of
            Just p -> show (round p :: Int) <> "%"
            Nothing -> T.unpack (baLevel b)
    cell th (Rect x (y + 6) 22 11) (fullness b) (baCharging b)
    font th FontWeightBold 12
    ink th
    rightAligned (x + w) (y + 16) amount
    -- The detail before the amount, and the name in what is left.
    font th FontWeightNormal 11
    amountSize <- textExtents amount
    detailSize <- textExtents (T.unpack (baDetail b))
    let taken = max 46 (textExtentsXadvance amountSize + 10)
    dim th
    rightAligned (x + w - taken) (y + 16) (T.unpack (baDetail b))
    ink th
    pangoLine th (x + 32) (y + 3) (w - 32 - taken - textExtentsXadvance detailSize - 8) 13 False (baName b)

-- | The fans: a picture of one, and how fast each turns.
cooling :: Theme -> Double -> Double -> Double -> [Double] -> Render ()
cooling th x y w fans = do
    let turning = any (> 0) fans
        (cx, cy) = (x + 11, y + 12)
    -- Three blades around a hub.
    if turning then rgba (accentColor th) 1 else track th
    forM_ [0, 1, 2 :: Int] $ \i -> do
        save
        translate cx cy
        rotate (fromIntegral i * 2 * pi / 3)
        newPath
        moveTo 0 0
        curveTo 2.5 (-2.5) 7 (-3) 6 (-7.5)
        curveTo 2.5 (-8) (-1) (-4.5) 0 0
        fill
        restore
    rgba (fst (cardFill th)) 1
    newPath >> arc cx cy 2 0 (2 * pi) >> fill
    ink th
    pangoLine th (x + 32) (y + 3) (w * 0.4) 13 False (if length fans == 1 then "Fan" else "Fans")
    font th FontWeightBold 12
    rightAligned (x + w) (y + 16) (if turning then intercalate " · " [show (round f :: Int) | f <- fans] <> " rpm" else "off")

-- | A pair of earbuds: their name and, under it, a picture and an amount
-- for each side and for the case, those that are known.
earbuds :: Theme -> Double -> Double -> Double -> Pods -> Render ()
earbuds th x y w worn = do
    ink th
    pangoLine th x (y + 3) w 13 False (pdName worn)
    let parts = [(label, at, part) | (label, at, Just part) <- [("L" :: String, 0, pdLeft worn), ("R", 80, pdRight worn), ("Case", 160, pdCase worn)]]
    forM_ parts $ \(label, at, (percent, charging)) -> do
        cell th (Rect (x + at) (y + 27) 22 11) (percent / 100) charging
        font th FontWeightNormal 11
        dim th
        moveTo (x + at + 30) (y + 37)
        showText label
        size <- textExtents label
        font th FontWeightBold 12
        ink th
        moveTo (x + at + 30 + textExtentsXadvance size + 5) (y + 37)
        showText (show (round percent :: Int) <> "%")

-- | The large picture of the computer's own battery, as full as it is, with
-- a bolt while it charges.
bigCell :: Theme -> Rect -> Double -> Bool -> Render ()
bigCell th (Rect x y w h) filled charging = do
    let (r, g, b) = chargeColor th filled
        inset = 4.5
    track th
    setLineWidth 2
    roundRect (Rect (x + 1) (y + 1) (w - 2) (h - 2)) 8
    stroke
    roundRect (Rect (x + w + 2) (y + h / 2 - 7) 4 14) 1.8
    fill
    -- The charge, cut to the rounded inside of the battery.
    save
    roundRect (Rect (x + inset) (y + inset) (w - 2 * inset) (h - 2 * inset)) 4.5
    clip
    withLinearPattern x 0 (x + w) 0 $ \pat -> do
        patternAddColorStopRGBA pat 0 r g b 0.7
        patternAddColorStopRGBA pat 1 r g b 1
        setSource pat
        rectangle (x + inset) (y + inset) (max 4 ((w - 2 * inset) * max 0 (min 1 filled))) (h - 2 * inset)
        fill
    restore
    when charging $ do
        let cx = x + w / 2
            cy = y + h / 2
            bolt = [(3.5, -13), (-7, 2), (-0.5, 2), (-3.5, 13), (7, -2), (0.5, -2)]
        newPath
        forM_ (zip [0 :: Int ..] bolt) $ \(i, (dx, dy)) -> (if i == 0 then moveTo else lineTo) (cx + dx) (cy + dy)
        closePath
        ink th
        fillPreserve
        setLineWidth 1.5
        setLineJoin LineJoinRound
        rgba (fst (cardFill th)) 1
        stroke

-- | The small picture of the battery of a device, as full as it is, with a
-- bolt while it charges.
cell :: Theme -> Rect -> Double -> Bool -> Render ()
cell th (Rect x y w h) filled charging = do
    track th
    setLineWidth 1.2
    roundRect (Rect (x + 0.6) (y + 0.6) (w - 1.2) (h - 1.2)) 2.5
    stroke
    roundRect (Rect (x + w + 0.8) (y + h / 2 - 2) 1.8 4) 0.8
    fill
    rgba (chargeColor th filled) 1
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
