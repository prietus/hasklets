-- | Cairo drawing primitives: card, round gauge and sparkline, styled by a 'Theme'.
module Draw
    ( Rect (..)
    , cardWidth
    , gridHeight
    , fitHeight
    , card
    , divider
    , gauge
    , Around (..)
    , sparkTile
    , roundRect
    , font
    , centered
    , rightAligned
    , pangoLine
    , levelColor
    , rgba
    , setColor
    , ink
    , dim
    , track
    , humanBytes
    , humanRate
    ) where

import Control.Monad (forM_, unless, when)
import Data.Foldable (toList)
import Data.Sequence (Seq)
import Data.Text (Text)
import Data.Text qualified as T
import GI.Cairo.Render
import GI.Cairo.Render.Connector (toRender)
import GI.Pango qualified as Pango
import GI.PangoCairo qualified as PangoCairo
import Text.Printf (printf)

import Theme

data Rect = Rect {rx, ry, rw, rh :: Double}

-- | Every card is this wide.
cardWidth :: Double
cardWidth = 300

{- | Cards are as tall as a whole number of units, on a grid that depends on
the space left between them: four units make a square, and a card of @a + b@
units is exactly as tall as one of @a@ on top of one of @b@. So the cards of
two columns side by side line up however they are combined.
-}
gridHeight :: Double -> Int -> Double
gridHeight gap units = fromIntegral units * (cardWidth + gap) / 4 - gap

-- | The shortest height on the grid that holds this much.
fitHeight :: Double -> Double -> Double
fitHeight gap natural = gridHeight gap (max 1 (ceiling ((natural + gap) * 4 / (cardWidth + gap) - 0.001)))

-- | Color for a load level: fine, high or critical.
levelColor :: Theme -> Double -> RGB
levelColor th f
    | f < 0.60 = okColor th
    | f < 0.85 = warnColor th
    | otherwise = critColor th

rgba :: RGB -> Double -> Render ()
rgba (r, g, b) = setSourceRGBA r g b

setColor :: RGBA -> Render ()
setColor (c, a) = rgba c a

-- | Main text color, secondary text color, and the unfilled part of gauges.
ink, dim, track :: Theme -> Render ()
ink = setColor . inkColor
dim = setColor . dimColor
track = setColor . trackColor

font :: Theme -> FontWeight -> Double -> Render ()
font th weight size = do
    selectFontFace (fontFamily th) FontSlantNormal weight
    setFontSize size

roundRect :: Rect -> Double -> Render ()
roundRect (Rect x y w h) r = do
    newPath
    arc (x + w - r) (y + r) r (-pi / 2) 0
    arc (x + w - r) (y + h - r) r 0 (pi / 2)
    arc (x + r) (y + h - r) r (pi / 2) pi
    arc (x + r) (y + r) r pi (3 * pi / 2)
    closePath

-- | Card background with its border.
card :: Theme -> Rect -> Render ()
card th r = do
    roundRect r (cardRadius th)
    setColor (cardFill th)
    fillPreserve
    setColor (cardBorder th)
    setLineWidth (cardBorderWidth th)
    stroke

divider :: Theme -> (Double, Double) -> (Double, Double) -> Render ()
divider th (x0, y0) (x1, y1) = do
    setColor (ruleColor th)
    setLineWidth 1
    newPath
    moveTo x0 y0
    lineTo x1 y1
    stroke

-- | Text centered horizontally on @cx@, with its baseline at @y@.
centered :: Double -> Double -> String -> Render ()
centered cx y s = do
    ext <- textExtents s
    moveTo (cx - textExtentsWidth ext / 2 - textExtentsXbearing ext) y
    showText s

-- | Text right-aligned at @xr@, with its baseline at @y@.
rightAligned :: Double -> Double -> String -> Render ()
rightAligned xr y s = do
    ext <- textExtents s
    moveTo (xr - textExtentsWidth ext - textExtentsXbearing ext) y
    showText s

{- | One line of text with Pango, for arbitrary text (song titles...): it
falls back to other fonts for missing glyphs and ellipsizes to the given
width. @(x, y)@ is the top-left corner; uses the current color.
-}
pangoLine :: Theme -> Double -> Double -> Double -> Double -> Bool -> Text -> Render ()
pangoLine th x y width size bold txt = do
    moveTo x y
    toRender $ \ctx -> do
        layout <- PangoCairo.createLayout ctx
        desc <- Pango.fontDescriptionNew
        Pango.fontDescriptionSetFamily desc (T.pack (fontFamily th))
        Pango.fontDescriptionSetAbsoluteSize desc (size * pangoScale)
        when bold $ Pango.fontDescriptionSetWeight desc Pango.WeightBold
        Pango.layoutSetFontDescription layout (Just desc)
        Pango.layoutSetWidth layout (round (width * pangoScale))
        Pango.layoutSetEllipsize layout Pango.EllipsizeModeEnd
        Pango.layoutSetText layout txt (-1)
        PangoCairo.showLayout ctx layout
  where
    pangoScale = fromIntegral Pango.SCALE

-- | What goes around a gauge, in a thin ring of its own.
data Around
    = -- | Nothing.
      Bare
    | -- | A part for each of these, as full as each is (0 to 1): the cores.
      Parts [Double]
    | -- | One more amount, from 0 to 1: the swap.
      Whole Double

{- | Round gauge with the value in the middle. @frac@ goes from 0 to 1. The
title is at the top left and a note at the top right; a caption goes under
the gauge, and a thin ring around it.
-}
gauge :: Theme -> Rect -> String -> String -> String -> Double -> Around -> Render ()
gauge th (Rect x y w h) title note caption frac around = do
    font th FontWeightNormal 12
    dim th
    moveTo x (y + 12)
    showText title
    font th FontWeightNormal 11
    rightAligned (x + w) (y + 12) note
    centered (x + w / 2) (y + h - 2) caption

    let cx = x + w / 2
        outer = min w (h - 36) / 2 - 1.5
        cy = y + 20 + outer + 1.5
        radius = outer - 8
        -- Where the gauge starts, how far it goes when full, and how thick it is.
        (a0, sweep, thickness) = case gaugeStyle th of
            Arc -> (0.75 * pi, 1.5 * pi, 0.24)
            Ring -> (-0.5 * pi, 2 * pi, 0.13)

    -- The thin ring around.
    setLineWidth 3
    case around of
        Bare -> pure ()
        Whole part -> do
            setLineCap LineCapRound
            track th
            newPath
            arc cx cy outer a0 (a0 + sweep)
            stroke
            when (part > 0.004) $ do
                rgba (accentColor th) 1
                newPath
                arc cx cy outer a0 (a0 + sweep * min 1 part)
                stroke
        Parts parts -> do
            setLineCap LineCapButt
            let n = length parts
                each = sweep / fromIntegral (max 1 n)
                between = min 0.07 (each * 0.3)
            forM_ (zip [0 :: Int ..] parts) $ \(i, part) -> do
                let from = a0 + each * fromIntegral i + between / 2
                    len = each - between
                track th
                newPath
                arc cx cy outer from (from + len)
                stroke
                when (part > 0.02) $ do
                    rgba (levelColor th part) 1
                    newPath
                    arc cx cy outer from (from + len * min 1 part)
                    stroke

    setLineCap LineCapRound
    setLineWidth (radius * thickness)
    track th
    newPath
    arc cx cy radius a0 (a0 + sweep)
    stroke
    rgba (levelColor th frac) 1
    newPath
    arc cx cy radius a0 (a0 + sweep * max 0.004 frac)
    stroke

    font th FontWeightBold (radius * 0.62)
    centered cx (cy + radius * 0.14) (show (round (frac * 100) :: Int))
    font th FontWeightNormal (radius * 0.28)
    dim th
    centered cx (cy + radius * 0.52) "%"

-- | Tile with a label, the current value and the series as a chart.
sparkTile :: Theme -> Rect -> String -> Seq Double -> Render ()
sparkTile th r@(Rect x y w h) title series = do
    let accent = accentColor th
    roundRect r (tileRadius th)
    setColor (tileFill th)
    fill

    font th FontWeightNormal 12
    dim th
    moveTo (x + 8) (y + 18)
    showText title

    let values = toList series
        (num, unit) = humanRate (if null values then 0 else last values)
    font th FontWeightBold 17
    rgba accent 1
    moveTo (x + 8) (y + 40)
    showText num
    numExt <- textExtents num
    font th FontWeightNormal 11
    moveTo (x + 8 + textExtentsXadvance numExt + 3) (y + 40)
    showText unit

    let top = y + 56
        bottom = y + h - 6
        left = x + 6
        right = x + w - 6
        n = length values
        peak = maximum (1024 : values)
        px i = left + (right - left) * fromIntegral i / fromIntegral (max 1 (n - 1))
        py v = bottom - (bottom - top) * v / peak
        pts = zip (map px [0 :: Int ..]) (map py values)
    -- The highest of the series, which is the top of the chart: a dashed
    -- line there and how much it is, where the value leaves room for it.
    when (n >= 2 && peak > 1024) $ do
        let (peakNum, peakUnit) = humanRate peak
            label = peakNum <> " " <> peakUnit
        font th FontWeightNormal 9
        size <- textExtents label
        when (x + 8 + textExtentsXadvance numExt + 3 + 26 < x + w - 8 - textExtentsXadvance size) $ do
            dim th
            rightAligned (x + w - 8) (top - 3) label
        setColor (ruleColor th)
        setLineWidth 1
        setDash [2, 3] 0
        newPath
        moveTo left (top + 0.5)
        lineTo right (top + 0.5)
        stroke
        setDash [] 0
    unless (n < 2) $ do
        save
        roundRect r (tileRadius th)
        clip
        case sparkStyle th of
            Area -> do
                -- Gradient fill under the curve.
                newPath
                moveTo left bottom
                forM_ pts (uncurry lineTo)
                lineTo right bottom
                closePath
                withLinearPattern 0 top 0 bottom $ \pat -> do
                    let (cr, cg, cb) = accent
                    patternAddColorStopRGBA pat 0 cr cg cb 0.30
                    patternAddColorStopRGBA pat 1 cr cg cb 0.02
                    setSource pat
                    fill
                -- The line.
                newPath
                forM_ (zip [0 :: Int ..] pts) $ \(i, (a, b)) ->
                    if i == 0 then moveTo a b else lineTo a b
                rgba accent 1
                setLineWidth 1.6
                setLineJoin LineJoinRound
                setLineCap LineCapRound
                stroke
            Bars -> do
                -- One bar per sample, at least a pixel tall.
                let slot = (right - left) / fromIntegral n
                    barW = max 1 (slot * 0.6)
                rgba accent 0.9
                forM_ (zip [0 :: Int ..] values) $ \(i, v) -> do
                    let bx = left + slot * fromIntegral i + (slot - barW) / 2
                        by = min (bottom - 1) (py v)
                    rectangle bx by barW (bottom - by)
                    fill
        restore

-- | Bytes per second to (number, unit).
humanRate :: Double -> (String, String)
humanRate bps
    | kb < 1000 = (printf "%.1f" kb, "kB/s")
    | otherwise = (printf "%.1f" (kb / 1024), "MB/s")
  where
    kb = bps / 1024

-- | Bytes as short text: "512 MB", "3.4 GB".
humanBytes :: Double -> String
humanBytes b
    | gb >= 100 = printf "%.0f GB" gb
    | gb >= 1 = printf "%.1f GB" gb
    | otherwise = printf "%.0f MB" (b / 1024 ^ (2 :: Int))
  where
    gb = b / 1024 ^ (3 :: Int)
