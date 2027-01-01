{-# LANGUAGE OverloadedStrings #-}

{- | Disk usage widget: a ring for the disk that holds the home directory,
split into the things that take the most space in it, what is being read
from the drives and written to them, and a bar for every other mount point.
-}
module Disks
    ( Disk
    , Disks (..)
    , noDisks
    , disksLoop
    , disksSize
    , renderDisks
    ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, catch, try)
import Control.Monad (forM_, unless, void, when)
import Data.GI.Base.GError (GError)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GI.Cairo.Render
import GHC.Clock (getMonotonicTime)
import GI.Gio qualified as Gio
import System.Directory (getHomeDirectory, listDirectory)
import System.FilePath (takeFileName)
import System.Process (proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Draw
import Theme

data Disk = Disk
    { dMount :: Text
    , dSize :: Double
    -- ^ Bytes.
    , dUsed :: Double
    , dHome :: Bool
    -- ^ The disk the home directory is on: drawn as the ring.
    , dLargest :: [(Text, Double)]
    -- ^ On the home disk: what takes the most space in the home directory
    -- (name and bytes), biggest first.
    }

-- | What the card shows.
data Disks = Disks
    { dsDisks :: [Disk]
    , dsDrive :: Text
    -- ^ The model of the largest drive that stays in the computer.
    , dsTemp :: Maybe Double
    -- ^ How warm a drive is, in degrees Celsius, where one says so.
    , dsRead, dsWrite :: [Double]
    -- ^ The bytes a second read from the drives and written to them, the
    -- last readings, the oldest first; empty where that cannot be known.
    }

noDisks :: Disks
noDisks = Disks [] "" Nothing [] []

-- Data ----------------------------------------------------------------------

-- | How many readings of the activity are kept for its chart.
pastKept :: Int
pastKept = 30

-- | At most this many are shown.
maxDisks :: Int
maxDisks = 4

-- | Filesystems that count as a disk (not tmpfs, proc, fuse...).
realFilesystems :: [Text]
realFilesystems =
    ["ext2", "ext3", "ext4", "btrfs", "xfs", "f2fs", "bcachefs", "zfs", "vfat", "exfat", "ntfs", "ntfs3", "fuseblk"]

-- | How many of the largest folders and files of the home directory are shown.
maxLargest :: Int
maxLargest = 4

-- | The home directory is measured again every this many usage checks
-- (every ten minutes): it takes a few seconds of disk reads.
scanEvery :: Int
scanEvery = 20

{- | Checks usage every 30 seconds, and what the drives are doing every
two, and hands it all to @publish@. The first result comes at once, without
the largest folders; they follow when the home directory has been measured.
-}
disksLoop :: (Disks -> IO ()) -> IO ()
disksLoop publish = do
    home <- getHomeDirectory
    largestRef <- newIORef []
    model <- driveModel
    sensor <- driveSensor
    let go :: Int -> [Disk] -> Maybe Double -> Maybe (Double, (Double, Double)) -> ([Double], [Double]) -> IO ()
        go tick known warm before (readPast, writePast) = do
            -- The slow things every fifteenth time.
            let slow = tick `mod` 15 == 0
            disks <- if slow then catMaybes <$> (mountPoints >>= mapM usage) else pure known
            temp <- if slow then maybe (pure Nothing) readNumber sensor else pure warm
            -- Measured apart: it takes seconds, and the drives are busy meanwhile.
            when (tick `mod` (15 * scanEvery) == 0) $
                void (forkIO (largestIn home >>= writeIORef largestRef))
            now <- getMonotonicTime
            counted <- driveBytes
            let keep past v = drop (length past + 1 - pastKept) past <> [v]
                past' = case (before, counted) of
                    (Just (then', (r0, w0)), Just (r, w))
                        | now > then' -> (keep readPast (max 0 (r - r0) / (now - then')), keep writePast (max 0 (w - w0) / (now - then')))
                    _ -> (readPast, writePast)
            largest <- readIORef largestRef
            publish (Disks (withHome (T.pack home) largest disks) model ((/ 1000) <$> temp) (fst past') (snd past'))
            threadDelay 2000000
            go (tick + 1) disks temp ((,) now <$> counted) past'
    go 0 [] Nothing Nothing ([], [])

-- | The drives of the computer: not the partitions, nor what is made of
-- them or of memory (dm, md, loop, zram).
drives :: IO [FilePath]
drives = do
    blocks <- either (\(_ :: IOException) -> []) id <$> try (listDirectory "/sys/block")
    pure [b | b <- blocks, not (any (`T.isPrefixOf` T.pack b) ["loop", "ram", "zram", "dm-", "md", "sr", "fd"])]

-- | The bytes read from all the drives and written to them since the
-- computer started, as @/proc/diskstats@ counts them in sectors of 512.
driveBytes :: IO (Maybe (Double, Double))
driveBytes = do
    mine <- drives
    stats <- try (TIO.readFile "/proc/diskstats")
    pure $ case stats of
        Left (_ :: IOException) -> Nothing
        Right txt ->
            let rows = [(r, w) | l <- T.lines txt, (_ : _ : name : _ : _ : r : _ : _ : _ : w : _) <- [T.words l], T.unpack name `elem` mine]
                count = sum . map (maybe 0 (* 512) . readMaybe . T.unpack)
             in if null rows then Nothing else Just (count (map fst rows), count (map snd rows))

-- | The model of the largest drive that is not removable, as it says it.
driveModel :: IO Text
driveModel = do
    mine <- drives
    sized <- mapM (\d -> (,) d <$> readNumber ("/sys/block/" <> d <> "/size")) mine
    fixed <- mapM (\(d, size) -> (,,) d size <$> readNumber ("/sys/block/" <> d <> "/removable")) sized
    case sortOn (\(_, size, _) -> Down size) [f | f@(_, _, removable) <- fixed, removable /= Just 1] of
        (d, _, _) : _ -> either (\(_ :: IOException) -> "") (T.unwords . T.words) <$> try (TIO.readFile ("/sys/block/" <> d <> "/device/model"))
        [] -> pure ""

-- | Where the temperature of a drive can be read: NVMe ones say it by
-- themselves, SATA ones with the drivetemp module.
driveSensor :: IO (Maybe FilePath)
driveSensor = do
    sensors <- either (\(_ :: IOException) -> []) id <$> try (listDirectory hwmon)
    named <- mapM (\d -> (,) d . either (\(_ :: IOException) -> "") T.strip <$> try (TIO.readFile (hwmon <> d <> "/name"))) sensors
    pure (listToMaybe [hwmon <> d <> "/temp1_input" | (d, name) <- sortOn fst named, name `elem` ["nvme", "drivetemp"]])
  where
    hwmon = "/sys/class/hwmon/"

readNumber :: FilePath -> IO (Maybe Double)
readNumber path = either (\(_ :: IOException) -> Nothing) (readMaybe . T.unpack . T.strip) <$> try (TIO.readFile path)

-- Marks the disk the home directory is on (the longest mount point that
-- contains it) and gives it the largest folders.
withHome :: Text -> [(Text, Double)] -> [Disk] -> [Disk]
withHome home largest disks = map mark disks
  where
    holders = sortOn (Down . T.length) [dMount d | d <- disks, dMount d `holds` home]
    mark d = case holders of
        (m : _) | m == dMount d -> d{dHome = True, dLargest = largest}
        _ -> d
    mount `holds` path = mount == "/" || mount == path || (mount <> "/") `T.isPrefixOf` path

{- | The folders and files directly in a directory (hidden ones too) that
take the most space, measured by @du@ at the lowest priority and without
leaving the filesystem. Empty if @du@ cannot be run.
-}
largestIn :: FilePath -> IO [(Text, Double)]
largestIn dir =
    ( do
        -- du exits with an error when it cannot read some folder: what it
        -- did measure is still good.
        (_, out, _) <- readCreateProcessWithExitCode (proc "nice" ["-n", "19", "du", "-x", "-a", "-d1", "-B1", "--", dir]) ""
        let entries =
                [ (T.pack (takeFileName path), bytes)
                | l <- lines out
                , (size, '\t' : path) <- [break (== '\t') l]
                , path /= dir
                , Just bytes <- [readMaybe size]
                ]
        pure (take maxLargest (sortOn (Down . snd) entries))
    )
        `catch` \(_ :: IOException) -> pure []

-- One mount point per device (the shortest: with btrfs subvolumes the same
-- device shows up several times).
mountPoints :: IO [Text]
mountPoints = do
    ls <- T.lines <$> TIO.readFile "/proc/mounts"
    let byDevice =
            M.fromListWith
                shorter
                [(dev, mnt) | l <- ls, (dev : mnt : fs : _) <- [T.words l], fs `elem` realFilesystems]
    pure (take maxDisks (sortOn (\m -> (T.length m, m)) (M.elems byDevice)))
  where
    shorter a b = if T.length a <= T.length b then a else b

usage :: Text -> IO (Maybe Disk)
usage mount =
    ( do
        file <- Gio.fileNewForPath (T.unpack mount)
        info <- Gio.fileQueryFilesystemInfo file "filesystem::size,filesystem::used" (Nothing :: Maybe Gio.Cancellable)
        size <- fromIntegral <$> Gio.fileInfoGetAttributeUint64 info "filesystem::size"
        used <- fromIntegral <$> Gio.fileInfoGetAttributeUint64 info "filesystem::used"
        pure (if size > 0 then Just (Disk mount size used False []) else Nothing)
    )
        `catch` \(_ :: GError) -> pure Nothing

-- Drawing -------------------------------------------------------------------

rowH :: Double
rowH = 38

-- Height of the block with the ring and of a line of its legend.
ringH, legendH :: Double
ringH = 112
legendH = 18

-- Height of the tile with what the drives are doing, and the space over it.
activityH :: Double
activityH = 56 + 8

-- | The height depends on which disks there are.
disksSize :: Double -> Disks -> (Double, Double)
disksSize gap state = (cardWidth, fitHeight gap (disksNatural state))

-- | Whether the drives say what they are doing.
active :: Disks -> Bool
active state = not (null (dsRead state))

-- | What the disks take, before the height is rounded up to the grid.
disksNatural :: Disks -> Double
disksNatural state = 46 + (if null homes then 0 else ringH) + (if active state then activityH else 0) + rowH * fromIntegral (length others) + padding
  where
    disks = dsDisks state
    (homes, others) = (filter dHome disks, filter (not . dHome) disks)
    padding
        | null disks = rowH
        | null others = 6
        | otherwise = 0

renderDisks :: Theme -> Double -> Disks -> Render ()
renderDisks th gap state = do
    let (w, h) = disksSize gap state
        pad = 18
        disks = dsDisks state
        (homes, others) = (filter dHome disks, filter (not . dHome) disks)
        busy = active state
        -- The height left over goes between the blocks, in equal parts.
        blocks = length (take 1 homes) + (if busy then 1 else 0) + length others
        spare = (h - disksNatural state) / fromIntegral (blocks + 1)
        warm = maybe "" (\t -> show (round t :: Int) <> " °C") (dsTemp state)
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText ("Disks" :: String)
    -- The drive and how warm it is, at the right of the title.
    font th FontWeightNormal 11
    rightAligned (w - pad) 30 warm
    warmSize <- textExtents warm
    let taken = if null warm then 0 else textExtentsXadvance warmSize + 10
        modelW = w - 2 * pad - 50 - taken
    unless (T.null (dsDrive state)) $ do
        -- From the right, as far as it fits.
        font th FontWeightNormal 11
        let fitting name = do
                size <- textExtents (T.unpack name)
                if textExtentsXadvance size <= modelW || T.length name <= 4
                    then pure name
                    else fitting (T.stripEnd (T.dropEnd 2 name) <> "…")
        name <- fitting (dsDrive state)
        rightAligned (w - pad - taken) 30 (T.unpack name)
    forM_ (take 1 homes) (renderHome th w pad (42 + spare))
    let afterHome = 42 + (if null homes then 0 else ringH + spare)
    when busy (activity th (Rect pad (afterHome + spare + 4) (w - 2 * pad) (activityH - 8)) (dsRead state) (dsWrite state))
    let top = afterHome + (if busy then activityH + spare else 0)
    forM_ (zip [0 :: Int ..] others) $ \(i, d) -> do
        let y = top + spare + (rowH + spare) * fromIntegral i
            frac = dUsed d / dSize d
            barY = y + 22
            barW = w - 2 * pad
        ink th
        pangoLine th pad y (barW * 0.45) 13 False (dMount d)
        font th FontWeightNormal 11
        dim th
        rightAligned (w - pad) (y + 12) (humanBytes (dUsed d) <> " of " <> humanBytes (dSize d))

        setLineWidth 6
        setLineCap LineCapRound
        track th
        newPath >> moveTo (pad + 3) barY >> lineTo (pad + barW - 3) barY >> stroke
        rgba (levelColor th frac) 1
        newPath >> moveTo (pad + 3) barY >> lineTo (pad + 3 + (barW - 6) * frac) barY >> stroke

{- What the drives are doing: what is read from them and written to them
each second, and the last minute of both as a chart.
-}
activity :: Theme -> Rect -> [Double] -> [Double] -> Render ()
activity th r@(Rect x y w h) readPast writePast = do
    roundRect r (tileRadius th)
    setColor (tileFill th)
    fill
    let kinds = [("Read" :: String, accentColor th, readPast, y + 23), ("Write", rainColor th, writePast, y + 43)]
    forM_ kinds $ \(label, color, past, base) -> do
        rgba color 1
        newPath >> arc (x + 14) (base - 4) 3.5 0 (2 * pi) >> fill
        font th FontWeightNormal 11
        dim th
        moveTo (x + 24) base
        showText label
        -- Both amounts start where the longer of the two words ends.
        labelSize <- textExtents ("Write" :: String)
        let (num, unit) = humanRate (if null past then 0 else last past)
        font th FontWeightBold 12
        ink th
        moveTo (x + 24 + textExtentsXadvance labelSize + 7) base
        showText (num <> " " <> unit)
    -- The chart: its top is the highest of both, and never less than 64 kB/s.
    let left = x + 138
        right = x + w - 10
        top = y + 10
        bottom = y + h - 9
        peak = maximum (65536 : readPast <> writePast)
        slot = (right - left) / fromIntegral pastKept
        py v = bottom - (bottom - top) * max 0 (min 1 (v / peak))
        points past = [(right - slot * (fromIntegral (length past - i) - 0.5), py v) | (i, v) <- zip [0 :: Int ..] past]
    track th
    setLineWidth 1
    newPath >> moveTo left (bottom + 0.5) >> lineTo right (bottom + 0.5) >> stroke
    forM_ (zip [0 :: Int ..] kinds) $ \(k, (_, color@(cr, cg, cb), past, _)) -> case sparkStyle th of
        Bars -> do
            -- Two thin bars for each reading, side by side.
            rgba color 0.9
            forM_ (points past) $ \(px, pyv) -> do
                let barTop = min (bottom - 1) pyv
                rectangle (px - slot * 0.4 + fromIntegral k * slot * 0.4) barTop (slot * 0.36) (bottom - barTop)
                fill
        Area -> unless (length past < 2) $ do
            let pts = points past
            newPath
            moveTo (fst (head pts)) bottom
            forM_ pts (uncurry lineTo)
            lineTo (fst (last pts)) bottom
            closePath
            withLinearPattern 0 top 0 bottom $ \pat -> do
                patternAddColorStopRGBA pat 0 cr cg cb 0.28
                patternAddColorStopRGBA pat 1 cr cg cb 0.02
                setSource pat
                fill
            newPath
            forM_ (zip [0 :: Int ..] pts) $ \(i, (px, pyv)) -> (if i == 0 then moveTo else lineTo) px pyv
            rgba color 1
            setLineWidth 1.4
            setLineJoin LineJoinRound
            setLineCap LineCapRound
            stroke

{- The home disk: a ring where every one of the largest folders has its own
colour, the rest of what is used is grey and the free space is the track;
next to it, the legend.
-}
renderHome :: Theme -> Double -> Double -> Double -> Disk -> Render ()
renderHome th w pad y d = do
    let radius = 40
        cx = pad + radius + 5
        cy = y + ringH / 2 - 4
        frac = dUsed d / dSize d
        largest = [(name, min bytes (dUsed d)) | (name, bytes) <- dLargest d]
        rest = max 0 (dUsed d - sum (map snd largest))
        colors = [accentColor th, rainColor th, sunColor th, okColor th]
        restColor = fst (dimColor th)
        -- Before the home directory has been measured the ring is a plain gauge.
        segments
            | null largest = [(levelColor th frac, 1, dUsed d)]
            | otherwise = zip3 colors (repeat 1) (map snd largest) <> [(restColor, 0.5, rest)]
        (a0, sweep, cap) = case gaugeStyle th of
            Arc -> (0.75 * pi, 1.5 * pi, LineCapRound)
            Ring -> (-0.5 * pi, 2 * pi, LineCapButt)
        gap = 0.045

    -- The ring.
    setLineWidth 10
    setLineCap cap
    track th
    newPath >> arc cx cy radius a0 (a0 + sweep) >> stroke
    setLineCap LineCapButt
    let draw _ [] = pure ()
        draw from ((color, alpha, bytes) : more) = do
            let to = from + sweep * bytes / dSize d
            -- A segment thinner than the gap between two still shows as a sliver.
            unless (bytes <= 0) $ do
                rgba color alpha
                newPath >> arc cx cy radius from (max (from + 0.012) (to - gap)) >> stroke
            draw to more
    draw a0 segments

    -- In the middle: how full it is.
    font th FontWeightBold 22
    if frac < 0.85 then ink th else rgba (critColor th) 1
    centered cx (cy + 5) (show (round (frac * 100) :: Int))
    font th FontWeightNormal 10
    dim th
    centered cx (cy + 19) "% used"

    -- Next to it: the mount point, the totals and the legend.
    let lx = cx + radius + 22
        lw = w - pad - lx
    ink th
    pangoLine th lx y (lw * 0.4) 13 True (dMount d)
    font th FontWeightNormal 11
    dim th
    rightAligned (w - pad) (y + 12) (humanBytes (dUsed d) <> " of " <> humanBytes (dSize d))
    forM_ (zip3 [0 :: Int ..] colors largest) $ \(i, color, (name, bytes)) -> do
        let ly = y + 26 + legendH * fromIntegral i
        rgba color 1
        newPath >> arc (lx + 4) (ly + 8) 4 0 (2 * pi) >> fill
        ink th
        pangoLine th (lx + 15) ly (lw - 15 - 62) 12 False ("~/" <> name)
        font th FontWeightNormal 11
        dim th
        rightAligned (w - pad) (ly + 12) (humanBytes bytes)
    when (null largest) $ do
        font th FontWeightNormal 11
        dim th
        moveTo lx (y + 44)
        showText (humanBytes (dSize d - dUsed d) <> " free")
