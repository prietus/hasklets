{-# LANGUAGE OverloadedStrings #-}

-- | Backups widget: what Luna (https://github.com/prietus/luna), a client for
-- Borg repositories, has to say about them. Luna keeps that on disk, so the
-- card is right whether its window is open or not.
module Luna
    ( Backups
    , lunaLoop
    , lunaSize
    , renderLuna
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM_, forever, unless, when)
import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GI.Cairo.Render
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

import Draw
import Theme

data Backups = Backups
    { bRepos :: Int
    , bArchives :: Int
    , bTotal :: Double
    -- ^ Bytes in every repository; zero until Luna has measured them.
    , bLargest :: [Repo]
    , bPlaces :: [Place]
    -- ^ How much is kept in each place; none with a Luna that does not say.
    , bSchedules :: [Schedule]
    }

data Repo = Repo
    { rName :: Text
    , rBytes :: Double
    }

-- | A place where repositories are kept, and how much is in it.
data Place = Place
    { plName :: Text
    , plProvider :: Text
    , plBytes :: Double
    }

data Schedule = Schedule
    { sLabel :: Text
    , sRunning :: Bool
    , sProgress :: Maybe Double
    -- ^ From 0 to 1, when the size of the previous run is known.
    , sBytes :: Maybe Double
    -- ^ Read so far in this run.
    , sError :: Maybe Text
    , sNext :: Maybe UTCTime
    }

-- Data ----------------------------------------------------------------------

{- | Asks Luna every half a minute, and every two seconds while a backup is
running. It hands @publish@ the overview or why there is none.
-}
lunaLoop :: (Either String Backups -> IO ()) -> IO ()
lunaLoop publish = forever $ do
    report <- overview
    publish report
    threadDelay . (* 1000000) $ case report of
        Right b | any sRunning (bSchedules b) -> 2
        Right _ -> 30
        Left _ -> 60

overview :: IO (Either String Backups)
overview = do
    -- An older Luna does not know the option and would open its window
    -- instead, so its version is asked first (every Luna answers that).
    installed <- run ["--version"]
    case installed of
        Left _ -> pure (Left "Luna is not installed")
        Right out
            | supported out -> do
                answer <- run ["--overview-json"]
                pure (answer >>= \json -> eitherDecodeStrict (TE.encodeUtf8 (T.pack json)) >>= parseEither backups)
            | otherwise -> pure (Left "Luna 0.1.3 or newer is needed")
  where
    run args = do
        result <- try (readProcessWithExitCode "luna" args "")
        pure $ case result of
            Left e -> Left (show (e :: IOException))
            Right (ExitSuccess, out, _) -> Right out
            Right (ExitFailure _, _, err) -> Left (takeWhile (/= '\n') err)
    -- "Luna 0.1.3"
    supported out = case words out of
        [_, number] | Just parts <- mapM readMaybe (splitOn '.' number) -> parts >= [0, 1, 3 :: Int]
        _ -> False
    splitOn c s = case break (== c) s of
        (a, _ : rest) -> a : splitOn c rest
        (a, []) -> [a]

backups :: Value -> Parser Backups
backups = withObject "overview" $ \o ->
    Backups
        <$> o .: "repoCount"
        <*> o .: "archiveCount"
        <*> o .: "totalUsageBytes"
        <*> (o .: "topRepos" >>= mapM repo)
        <*> (o .:? "byProvider" .!= [] >>= mapM place)
        <*> (o .: "schedules" >>= mapM schedule)
  where
    repo = withObject "repository" $ \r -> Repo <$> r .: "name" <*> r .: "bytes"
    place = withObject "place" $ \p -> Place <$> p .: "label" <*> p .: "providerKey" <*> p .: "bytes"
    schedule = withObject "schedule" $ \s -> do
        repository <- s .: "repoName"
        name <- s .: "scheduleName"
        Schedule (repository <> " · " <> name)
            <$> s .: "running"
            <*> s .:? "progress"
            <*> s .:? "progressBytes"
            <*> s .:? "lastError"
            <*> s .:? "nextFire"

-- Drawing -------------------------------------------------------------------

-- | A square, whatever the space between cards.
lunaSize :: (Double, Double)
lunaSize = (cardWidth, cardWidth)

-- | Repositories the ring and its legend have room for.
maxRepos :: Int
maxRepos = 5

-- | @now@ is in seconds since the epoch. Nothing yet is 'Nothing'.
renderLuna :: Theme -> Double -> Maybe (Either String Backups) -> Render ()
renderLuna th now report = do
    let (w, h) = lunaSize
        pad = 18
        note s = do
            font th FontWeightNormal 12
            dim th
            centered (w / 2) (h / 2 + 10) s
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText ("Backups" :: String)
    case report of
        Nothing -> note "Loading…"
        Just (Left problem) -> note problem
        Just (Right b) -> do
            let schedules = bSchedules b
                running = filter sRunning schedules
                failed = [s | s <- schedules, not (sRunning s), Just _ <- [sError s]]
                -- How things are, in a word.
                (color, word)
                    | not (null failed) = (critColor th, show (length failed) <> " failed")
                    | not (null running) = (accentColor th, "backing up")
                    | otherwise = (okColor th, "up to date")
            font th FontWeightNormal 11
            rgba color 1
            rightAligned (w - pad) 30 word
            ext <- textExtents word
            newPath
            arc (w - pad - textExtentsXadvance ext - 9) 26 3.2 0 (2 * pi)
            fill

            -- A ring with everything that is kept: a piece for each of the
            -- largest repositories, each in a color of its own, and in grey
            -- what the others add up to.
            let repos = zip3 (take maxRepos (sortOn (Down . rBytes) (bLargest b))) (distinct [accentColor th, sunColor th, okColor th, warnColor th, rainColor th, critColor th, inkColor' th]) (repeat 1)
                shown = sum [rBytes r | (r, _, _) <- repos]
                whole = max 1 (max (bTotal b) shown)
                rest = whole - shown
                radius = 44
                cx = pad + radius + 5
                cy = 104
                (a0, sweep, cap) = case gaugeStyle th of
                    Arc -> (0.75 * pi, 1.5 * pi, LineCapRound)
                    Ring -> (-0.5 * pi, 2 * pi, LineCapButt)
                segments = [(tint, alpha, rBytes r) | (r, tint, alpha) <- repos] <> [(fst (dimColor th), 0.5, rest) | rest > 0.005 * whole]
                piece _ [] = pure ()
                piece from ((tint, alpha, bytes) : more) = do
                    let to = from + sweep * bytes / whole
                    -- A piece thinner than the gap between two still shows as a sliver.
                    unless (bytes <= 0) $ do
                        rgba tint alpha
                        newPath >> arc cx cy radius from (max (from + 0.012) (to - 0.045)) >> stroke
                    piece to more
            setLineWidth 10
            setLineCap cap
            track th
            newPath >> arc cx cy radius a0 (a0 + sweep) >> stroke
            setLineCap LineCapButt
            piece a0 segments

            -- In the middle, all of it.
            if bTotal b > 0
                then do
                    let (amount, unit) = break (== ' ') (humanBytes (bTotal b))
                    font th FontWeightBold 20
                    ink th
                    centered cx (cy + 4) amount
                    font th FontWeightNormal 10
                    dim th
                    centered cx (cy + 18) (drop 1 unit)
                else do
                    font th FontWeightNormal 10
                    dim th
                    centered cx (cy + 4) "not measured"

            -- Next to it, which piece is which.
            let lx = cx + radius + 18
                lw = w - pad - lx
                barW = w - 2 * pad
                rowsH = 19 * fromIntegral (length repos)
            forM_ (zip [0 :: Int ..] repos) $ \(i, (r, tint, alpha)) -> do
                let ly = cy - rowsH / 2 - 2 + 19 * fromIntegral i
                rgba tint alpha
                newPath >> arc (lx + 4) (ly + 8) 4 0 (2 * pi) >> fill
                ink th
                pangoLine th (lx + 15) ly (lw - 15 - 58) 12 False (rName r)
                font th FontWeightNormal 11
                dim th
                rightAligned (w - pad) (ly + 12) (humanBytes (rBytes r))
            when (bTotal b <= 0 && null repos) $ do
                font th FontWeightNormal 11
                dim th
                moveTo lx (cy + 4)
                showText ("Open Luna to measure" :: String)

            -- Under them, where it all is: a bar shared out between the
            -- places, and what each one holds.
            font th FontWeightNormal 11
            dim th
            moveTo pad 182
            showText (count (bRepos b) "repository" "repositories" <> " · " <> count (bArchives b) "archive" "archives")
            let kept = sortOn (Down . plBytes) (filter ((> 0) . plBytes) (bPlaces b))
                all' = sum (map plBytes kept)
                -- The places are told apart by how light they are, not by
                -- a color, which here says which repository is which.
                shade p = fromMaybe 0.25 (lookup (plProvider p) (zip (map plProvider kept) [0.9, 0.5, 0.28]))
                share _ [] = pure ()
                share from (p : more) = do
                    let wide = (barW - 6) * plBytes p / all'
                    rgba (inkColor' th) (shade p)
                    -- The gap between two is what the round ends take.
                    newPath >> moveTo from 198 >> lineTo (from + max 0.5 (wide - (if null more then 0 else 8))) 198 >> stroke
                    share (from + wide) more
                label _ [] = pure ()
                label from (p : more) = do
                    let text = T.unpack (plName p) <> " " <> humanBytes (plBytes p)
                    rgba (inkColor' th) (shade p)
                    newPath >> arc (from + 4) 217 3.5 0 (2 * pi) >> fill
                    font th FontWeightNormal 11
                    dim th
                    moveTo (from + 13) 221
                    showText text
                    size <- textExtents text
                    -- Those that do not fit are left out.
                    let next = from + 13 + textExtentsXadvance size + 14
                    when (next < w - pad - 60) (label next more)
            unless (null kept) $ do
                setLineWidth 6
                setLineCap LineCapRound
                share (pad + 3) kept
                label pad (take 3 kept)

            -- At the bottom, the news: what is running, what failed, or what comes next.
            divider th (pad, h - 50) (w - pad, h - 50)
            case (running, failed) of
                (s : _, _) -> do
                    let amount = case (sProgress s, sBytes s) of
                            (Just p, _) -> show (round (p * 100) :: Int) <> " %"
                            (Nothing, Just bytes) | bytes > 0 -> humanBytes bytes
                            _ -> ""
                    font th FontWeightBold 11
                    rgba (accentColor th) 1
                    rightAligned (w - pad) (h - 30) amount
                    ink th
                    pangoLine th pad (h - 42) (barW - 70) 12 False (sLabel s)
                    setLineWidth 4
                    setLineCap LineCapRound
                    track th
                    newPath >> moveTo (pad + 2) (h - 16) >> lineTo (w - pad - 2) (h - 16) >> stroke
                    -- Without a size to compare with there is no bar to fill.
                    forM_ (sProgress s) $ \p -> do
                        rgba (accentColor th) 1
                        newPath >> moveTo (pad + 2) (h - 16) >> lineTo (pad + 2 + (barW - 4) * max 0.01 (min 1 p)) (h - 16) >> stroke
                ([], s : _) -> do
                    rgba (critColor th) 1
                    pangoLine th pad (h - 42) barW 12 True (sLabel s)
                    forM_ (sError s) $ \problem ->
                        pangoLine th pad (h - 25) barW 11 False (T.takeWhile (/= '\n') problem)
                ([], []) -> case listToMaybe (sortOn snd [(s, at) | s <- schedules, Just at <- [sNext s]]) of
                    Just (s, at) -> do
                        font th FontWeightNormal 11
                        dim th
                        moveTo pad (h - 24)
                        showText ("Next" :: String)
                        rightAligned (w - pad) (h - 24) (wait (realToFrac (utcTimeToPOSIXSeconds at) - now))
                        ink th
                        pangoLine th (pad + 34) (h - 36) (barW - 34 - 70) 12 False (sLabel s)
                    Nothing -> do
                        font th FontWeightNormal 11
                        dim th
                        moveTo pad (h - 24)
                        showText ("No scheduled backups" :: String)
  where
    count :: Int -> String -> String -> String
    count 1 one _ = "1 " <> one
    count n _ many = show n <> " " <> many

-- | The color of the text, without how solid it is.
inkColor' :: Theme -> RGB
inkColor' = fst . inkColor

-- | The colors of a list that can be told from those before them: a theme
-- may have two that are nearly the same, and the accent can be set by hand
-- to any of the others.
distinct :: [RGB] -> [RGB]
distinct = foldl (\kept c -> if any (near c) kept then kept else kept <> [c]) []
  where
    near (r, g, b) (r', g', b') = abs (r - r') + abs (g - g') + abs (b - b') < 0.3

-- | Seconds until something as short text.
wait :: Double -> String
wait s
    | s < 60 = "now"
    | s < 3600 = "in " <> show (floor (s / 60) :: Int) <> " min"
    | s < 86400 = "in " <> show (floor (s / 3600) :: Int) <> " h"
    | otherwise = "in " <> show (floor (s / 86400) :: Int) <> " d"
