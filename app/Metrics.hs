-- | System metrics read from /proc.
module Metrics
    ( Raw
    , Rates (..)
    , readRaw
    , rates
    , Memory (..)
    , readMemory
    , readCpuTicks
    , cpuTempSensor
    , readCpuTemp
    , readCpuGHz
    ) where

import Control.Exception (IOException, try)
import Data.Char (isDigit)
import Data.Maybe (listToMaybe, mapMaybe)
import System.Directory (listDirectory)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import Text.Read (readMaybe)

-- | Cumulative counters at one instant; rates come from subtracting two.
data Raw = Raw
    { rawTime :: !Double
    , rawCpuBusy :: !Double
    , rawCpuTotal :: !Double
    , rawCores :: ![(Double, Double)]
    -- ^ The same two counts for each core.
    , rawRx :: !Double
    , rawTx :: !Double
    }

data Rates = Rates
    { cpuFraction :: !Double
    -- ^ 0..1
    , coreFractions :: ![Double]
    -- ^ The same for each core.
    , upBytesPerSec :: !Double
    , downBytesPerSec :: !Double
    }

readRaw :: IO Raw
readRaw = do
    t <- getMonotonicTime
    stat <- TIO.readFile "/proc/stat"
    let (busy, total) = parseCpu stat
    (rx, tx) <- parseNet <$> TIO.readFile "/proc/net/dev"
    pure (Raw t busy total (parseCores stat) rx tx)

rates :: Raw -> Raw -> Rates
rates old new =
    Rates
        { cpuFraction = clamp01 (safeDiv (rawCpuBusy new - rawCpuBusy old) dTotal)
        , coreFractions =
            -- A core can be switched off and on: then there is nothing to compare.
            if length (rawCores old) == length (rawCores new)
                then [clamp01 (safeDiv (busy - busy0) (total - total0)) | ((busy0, total0), (busy, total)) <- zip (rawCores old) (rawCores new)]
                else map (const 0) (rawCores new)
        , upBytesPerSec = max 0 (safeDiv (rawTx new - rawTx old) dt)
        , downBytesPerSec = max 0 (safeDiv (rawRx new - rawRx old) dt)
        }
  where
    dt = rawTime new - rawTime old
    dTotal = rawCpuTotal new - rawCpuTotal old

-- | The memory and the swap, in bytes.
data Memory = Memory
    { memFraction :: !Double
    -- ^ Of the memory in use (0..1), based on MemAvailable.
    , memUsed :: !Double
    , memTotal :: !Double
    , swapUsed :: !Double
    , swapTotal :: !Double
    -- ^ 0 where there is no swap.
    }

readMemory :: IO Memory
readMemory = do
    ls <- T.lines <$> TIO.readFile "/proc/meminfo"
    let field name = case [v | l <- ls, (k : v : _) <- [T.words l], k == T.pack name] of
            (v : _) -> number v * 1024
            [] -> 0
        total = field "MemTotal:"
        used = total - field "MemAvailable:"
        swap = field "SwapTotal:"
    pure (Memory (clamp01 (safeDiv used total)) used total (max 0 (swap - field "SwapFree:")) swap)

{- | Where the temperature of the processor can be read, if anywhere: the
sensor of the processor itself (AMD's k10temp, Intel's coretemp, those of
ARM boards), or else what the firmware calls the temperature of the machine.
-}
cpuTempSensor :: IO (Maybe FilePath)
cpuTempSensor = do
    sensors <- either (const []) id <$> (try (listDirectory hwmon) :: IO (Either IOException [FilePath]))
    named <- mapM (\d -> (,) d . either (const T.empty) T.strip <$> readText (hwmon <> d <> "/name")) sensors
    pure (listToMaybe [hwmon <> d <> "/temp1_input" | wanted <- preferred, (d, name) <- named, name == T.pack wanted])
  where
    hwmon = "/sys/class/hwmon/"
    preferred = ["k10temp", "coretemp", "zenpower", "cpu_thermal", "cpu-thermal", "acpitz"]

-- | The temperature there, in degrees Celsius.
readCpuTemp :: FilePath -> IO (Maybe Double)
readCpuTemp path = either (const Nothing) (fmap (/ 1000) . readMaybe . T.unpack . T.strip) <$> readText path

-- | How fast the cores are running right now, on average, in GHz; nothing
-- where the kernel does not say.
readCpuGHz :: IO (Maybe Double)
readCpuGHz = do
    txt <- either (const T.empty) id <$> readText "/proc/cpuinfo"
    let mhz = [v | l <- T.lines txt, T.pack "cpu MHz" `T.isPrefixOf` l, Just v <- [readMaybe (T.unpack (T.strip (T.drop 1 (T.dropWhile (/= ':') l))))]]
    pure (if null mhz then Nothing else Just (sum mhz / fromIntegral (length mhz) / 1000))

readText :: FilePath -> IO (Either IOException Text)
readText = try . TIO.readFile

-- | Cumulative CPU ticks across all cores, and how many cores there are.
readCpuTicks :: IO (Double, Int)
readCpuTicks = do
    txt <- TIO.readFile "/proc/stat"
    let cores = length [() | l <- T.lines txt, Just r <- [T.stripPrefix (T.pack "cpu") l], Just (c, _) <- [T.uncons r], isDigit c]
    pure (snd (parseCpu txt), max 1 cores)

-- First line of /proc/stat: cpu user nice system idle iowait irq softirq steal ...
parseCpu :: Text -> (Double, Double)
parseCpu txt = case T.lines txt of
    (l : _) | (_ : fields) <- T.words l ->
        let vs = map number (take 8 fields)
            idle = sum (take 2 (drop 3 vs))
            total = sum vs
         in (total - idle, total)
    _ -> (0, 0)

-- The lines of /proc/stat after the first, one for each core: cpu0, cpu1...
parseCores :: Text -> [(Double, Double)]
parseCores txt =
    [ parseCpu l
    | l <- drop 1 (T.lines txt)
    , Just rest <- [T.stripPrefix (T.pack "cpu") l]
    , Just (c, _) <- [T.uncons rest]
    , isDigit c
    ]

-- Sums rx/tx over every interface except loopback.
parseNet :: Text -> (Double, Double)
parseNet txt = (sum (map fst rows), sum (map snd rows))
  where
    rows = mapMaybe row (drop 2 (T.lines txt))
    row l = case T.breakOn (T.pack ":") l of
        (name, rest)
            | not (T.null rest)
            , T.strip name /= T.pack "lo"
            , fields <- map number (T.words (T.drop 1 rest))
            , length fields >= 9 ->
                Just (fields !! 0, fields !! 8)
        _ -> Nothing

number :: Text -> Double
number = maybe 0 fromInteger . readMaybe . T.unpack

safeDiv :: Double -> Double -> Double
safeDiv _ 0 = 0
safeDiv a b = a / b

clamp01 :: Double -> Double
clamp01 = max 0 . min 1
