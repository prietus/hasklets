{-# LANGUAGE OverloadedStrings #-}

-- | Clock widget: the time and the date, in one of several looks. A click
-- on the card brings the next one.
module Clock
    ( ClockStyle (..)
    , clockStyleName
    , clockStyleNamed
    , clockSize
    , renderClock
    ) where

import Control.Monad (forM_, unless, when)
import Data.Fixed (mod')
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import GI.Cairo.Render

import Draw
import Theme

data ClockStyle
    = -- | The time in large figures over the date.
      Digital
    | -- | A dial with its three hands, next to the date.
      Analog
    | -- | A tile for each figure, as in the clocks whose figures flip.
      Flip
    | -- | A ring for the hours, one for the minutes and one for the seconds.
      Rings
    deriving (Eq, Enum, Bounded)

-- | What each is called in the configuration.
clockStyleName :: ClockStyle -> Text
clockStyleName s = case s of
    Digital -> "digital"
    Analog -> "analog"
    Flip -> "flip"
    Rings -> "rings"

-- | The look with that name, or the first one.
clockStyleNamed :: Text -> ClockStyle
clockStyleNamed name = fromMaybe Digital (find ((== name) . clockStyleName) [minBound .. maxBound])

-- | Half as tall as it is wide, on the grid.
clockSize :: Double -> (Double, Double)
clockSize gap = (cardWidth, gridHeight gap 2)

pad :: Double
pad = 18

renderClock :: Theme -> Double -> ClockStyle -> LocalTime -> Render ()
renderClock th gap style now = do
    let (w, h) = clockSize gap
        tod = localTimeOfDay now
        (hour, minute) = (todHour tod, todMin tod)
        seconds = realToFrac (todSec tod) :: Double
        hhmm = two hour <> ":" <> two minute
        said = formatTime defaultTimeLocale
        -- "Friday, 1 January", "1 January", "Week 53 · 2027".
        longDate = said "%A, %-e %B" now
        weekday = said "%A" now
        date = said "%-e %B" now
        week = said "Week %V · %G" now
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    case style of
        Digital -> do
            -- The figures and the seconds after them, centred as one.
            let (big, small) = (54, 22)
            wide <- figuresWidth th FontWeightBold big hhmm
            narrow <- figuresWidth th FontWeightBold small (two (floor seconds))
            let x = (w - wide - 8 - narrow) / 2
                base = h / 2 + 8
            ink th
            figures th FontWeightBold big x base hhmm
            rgba (accentColor th) 1
            figures th FontWeightBold small (x + wide + 8) base (two (floor seconds))
            font th FontWeightNormal 13
            dim th
            centered (w / 2) (base + 26) longDate
            -- How much of the minute has gone by.
            bar th pad (h - 14) (w - 2 * pad) (seconds / 60)
        Analog -> do
            let r = h / 2 - 17
                (cx, cy) = (pad + r, h / 2)
                tx = cx + r + 22
            dial th cx cy r hour minute seconds
            font th FontWeightBold 20
            ink th
            moveTo tx (cy - 8)
            showText weekday
            dim th
            pangoLine th tx (cy + 1) (w - pad - tx) 13 False (T.pack date)
            rgba (accentColor th) 1
            pangoLine th tx (cy + 22) (w - pad - tx) 12 False (T.pack week)
        Flip -> do
            let (tileW, tileH, between, middle) = (52, 68, 6, 20)
                total = 4 * tileW + 2 * between + middle
                x0 = (w - total) / 2
                y0 = (h - tileH) / 2 - 11
                at i = x0 + fromIntegral i * (tileW + between) + (if i >= (2 :: Int) then middle - between else 0)
            forM_ (zip [0 ..] (two hour <> two minute)) $ \(i, c) -> do
                roundRect (Rect (at i) y0 tileW tileH) (min 10 (tileRadius th))
                setColor (tileFill th)
                fill
                font th FontWeightBold 46
                ink th
                centered (at i + tileW / 2) (y0 + tileH / 2 + 16) [c]
                -- Where the two halves of the figure meet.
                rgba (fst (cardFill th)) 0.9
                setLineWidth 1.5
                newPath
                moveTo (at i) (y0 + tileH / 2)
                lineTo (at i + tileW) (y0 + tileH / 2)
                stroke
            -- The two dots between hours and minutes beat with the seconds.
            let dotsX = at 2 - middle / 2
            rgba (accentColor th) (if even (floor seconds :: Int) then 1 else 0.3)
            forM_ [-10, 10] $ \dy -> do
                newPath
                arc dotsX (y0 + tileH / 2 + dy) 3 0 (2 * pi)
                fill
            font th FontWeightNormal 12
            dim th
            centered (w / 2) (y0 + tileH + 21) longDate
        Rings -> do
            let r = h / 2 - 20
                (cx, cy) = (pad + r + 3, h / 2)
                tx = cx + r + 24
                turns =
                    [ (r, accentColor th, (fromIntegral (hour `mod` 12) + fromIntegral minute / 60) / 12)
                    , (r - 12, rainColor th, (fromIntegral minute + seconds / 60) / 60)
                    , (r - 24, sunColor th, seconds / 60)
                    ]
            setLineWidth 7
            setLineCap LineCapRound
            forM_ turns $ \(radius, color, part) -> do
                track th
                newPath
                arc cx cy radius 0 (2 * pi)
                stroke
                rgba color 1
                newPath
                arc cx cy radius (-pi / 2) (-pi / 2 + 2 * pi * max 0.004 part)
                stroke
            wide <- figuresWidth th FontWeightBold 32 hhmm
            ink th
            figures th FontWeightBold 32 tx (cy + 2) hhmm
            rgba (sunColor th) 1
            figures th FontWeightBold 14 (tx + wide + 5) (cy + 2) (two (floor seconds))
            dim th
            pangoLine th tx (cy + 12) (w - pad - tx) 13 False (T.pack (said "%a, %-e %B" now))
  where
    two :: Int -> String
    two n = (if n < 10 then "0" else "") <> show n

{- | Figures drawn each in a place as wide as the widest of them, so the
time does not move sideways as its figures change; what is not a figure (the
colon) takes only what it needs. @(x, y)@ is where the baseline starts.
-}
figures :: Theme -> FontWeight -> Double -> Double -> Double -> String -> Render ()
figures th weight size x y text = do
    font th weight size
    place <- figurePlace
    let go _ [] = pure ()
        go at (c : rest) = do
            ext <- textExtents [c]
            if c `elem` ['0' .. '9']
                then do
                    moveTo (at + (place - textExtentsXadvance ext) / 2) y
                    showText [c]
                    go (at + place) rest
                else do
                    moveTo at y
                    showText [c]
                    go (at + textExtentsXadvance ext) rest
    go x text

-- | How wide 'figures' draws this.
figuresWidth :: Theme -> FontWeight -> Double -> String -> Render Double
figuresWidth th weight size text = do
    font th weight size
    place <- figurePlace
    others <- mapM advance (filter (`notElem` ['0' .. '9']) text)
    pure (place * fromIntegral (length (filter (`elem` ['0' .. '9']) text)) + sum others)

-- | How far a character moves the pen, in the font that is set.
advance :: Char -> Render Double
advance c = textExtentsXadvance <$> textExtents [c]

-- | The widest of the ten figures in the font that is set.
figurePlace :: Render Double
figurePlace = maximum <$> mapM advance ['0' .. '9']

-- | A thin bar, this much of it filled (0 to 1).
bar :: Theme -> Double -> Double -> Double -> Double -> Render ()
bar th x y w part = do
    setLineWidth 3
    setLineCap LineCapRound
    track th
    newPath >> moveTo x y >> lineTo (x + w) y >> stroke
    unless (part <= 0) $ do
        rgba (accentColor th) 1
        newPath >> moveTo x y >> lineTo (x + w * min 1 part) y >> stroke

-- | The dial of a clock, with its marks and its three hands.
dial :: Theme -> Double -> Double -> Double -> Int -> Int -> Double -> Render ()
dial th cx cy r hour minute seconds = do
    newPath
    arc cx cy r 0 (2 * pi)
    setColor (tileFill th)
    fillPreserve
    track th
    setLineWidth 1.5
    stroke
    -- A mark for each hour, longer and brighter at the quarters.
    setLineCap LineCapRound
    forM_ [0 .. 11 :: Int] $ \i -> do
        let a = fromIntegral i * pi / 6
            quarter = i `mod` 3 == 0
            from = r - (if quarter then 9 else 6)
        if quarter then ink th else dim th
        setLineWidth (if quarter then 2 else 1.2)
        newPath
        moveTo (cx + from * sin a) (cy - from * cos a)
        lineTo (cx + (r - 3.5) * sin a) (cy - (r - 3.5) * cos a)
        stroke
    let minutes = fromIntegral minute + seconds / 60
        hours = fromIntegral (hour `mod` 12) + minutes / 60
        hand width len back turn = do
            let a = 2 * pi * (turn `mod'` 1)
            setLineWidth width
            newPath
            moveTo (cx - back * sin a) (cy + back * cos a)
            lineTo (cx + len * sin a) (cy - len * cos a)
            stroke
    ink th
    hand 4 (r * 0.52) 0 (hours / 12)
    hand 2.8 (r * 0.78) 0 (minutes / 60)
    rgba (accentColor th) 1
    -- The second hand moves in steps, as the card is drawn once a second.
    hand 1.4 (r * 0.84) (r * 0.18) (fromIntegral (floor seconds :: Int) / 60)
    newPath
    arc cx cy 3.2 0 (2 * pi)
    fill
    when (r > 20) $ do
        rgba (fst (cardFill th)) 1
        newPath
        arc cx cy 1.2 0 (2 * pi)
        fill
