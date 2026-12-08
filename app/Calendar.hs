{-# LANGUAGE OverloadedStrings #-}

-- | Calendar widget: the month, with its holidays and the days that have
-- something marked, and what comes next under it. The events come from
-- CalDAV accounts (iCloud, Google, any server), iCal addresses and the
-- calendars of GNOME Calendar; the public holidays, from where one lives.
module Calendar
    ( Agenda
    , Holidays (..)
    , noHolidays
    , emptyAgenda
    , calendarLoop
    , calendarSize
    , calendarLines
    , renderCalendar
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (forM, forM_, when)
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.!=), (.:), (.:?))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (lefts, rights)
import Data.GI.Base.BasicTypes (GVariant)
import Data.GI.Base.GError (GError)
import Data.GI.Base.GVariant
import Data.List (find, nub, nubBy, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time
import Data.Time.Zones (TZ, loadLocalTZ, loadSystemTZ, localTimeToUTCTZ, utcTZ, utcToLocalTimeTZ)
import GI.Cairo.Render hiding (status)
import GI.Gio qualified as Gio
import Numeric (readHex)
import System.Exit (ExitCode (..))
import System.IO (hClose, hPutStrLn, stderr)
import System.Process
import Text.XML.Light (Element, QName (qName), filterElementsName, findAttrBy, parseXMLDoc, strContent)

import Accounts
import Draw
import Ical
import Theme

data Event = Event
    { evStart :: LocalTime
    , evEnd :: LocalTime
    -- ^ Both in the system's time zone.
    , evAllDay :: Bool
    , evTitle :: Text
    , evColor :: Maybe RGB
    -- ^ The calendar's own color, when the server gives one.
    , evHoliday :: Bool
    -- ^ A public holiday, not an event of an account.
    }

-- | The public holidays to list among the events.
data Holidays = Holidays
    { hoCountry :: Text
    -- ^ Two letters, @"ES"@; empty for none. Its holidays are asked to
    -- date.nager.at.
    , hoRegion :: Text
    -- ^ A part of the country with holidays of its own, @"ES-AN"@; empty for
    -- only those of the whole country.
    , hoExtra :: [(Day, Text)]
    -- ^ Days added by hand: those of a town, which no service knows.
    }
    deriving (Eq)

noHolidays :: Holidays
noHolidays = Holidays "" "" []

data Agenda = Agenda
    { agEvents :: [Event]
    , agErrors :: [Text]
    , agConfigured :: Bool
    -- ^ Whether there is any account.
    , agLoaded :: Bool
    , agHolidays :: [(Day, Text)]
    -- ^ Those of the country, as they were last fetched.
    , agHolidaysOn :: Maybe Day
    -- ^ The day they were fetched: once a day is enough.
    }

emptyAgenda :: Agenda
emptyAgenda = Agenda [] [] False False [] Nothing

-- | Days ahead that are fetched, at least.
horizon :: Integer
horizon = 14

-- | The days that are fetched, from the first to the one after the last:
-- the whole of this month, for its page, and the days ahead, for the list.
window :: Day -> (Day, Day)
window today = (fromGregorian y m 1, max (addDays horizon today) (addGregorianMonthsClip 1 (fromGregorian y m 1)))
  where
    (y, m, _) = toGregorian today

-- Loop ----------------------------------------------------------------------

-- | Hands the agenda to @publish@ every minute (so finished events drop off)
-- and fetches it again every ten. Meant to run on its own thread.
calendarLoop :: Holidays -> (Agenda -> IO ()) -> IO ()
calendarLoop holidays publish = go (0 :: Int) emptyAgenda
  where
    go n previous = do
        agenda <- if n `mod` 10 == 0 then refresh holidays previous else pure previous
        publish agenda
        threadDelay (60 * 1000000)
        go (n + 1) agenda

refresh :: Holidays -> Agenda -> IO Agenda
refresh holidays previous = do
    zone <- localZone
    today <- localDay . utcToLocalTimeTZ zone <$> getCurrentTime
    (national, fetchedOn, holidayErrors) <-
        if T.null (hoCountry holidays) || agHolidaysOn previous == Just today
            then pure (agHolidays previous, agHolidaysOn previous, [])
            else do
                fetched <- fetchHolidays holidays today
                pure $ case fetched of
                    Right days -> (days, Just today, [])
                    -- Those of an earlier day are better than nothing.
                    Left err -> (agHolidays previous, agHolidaysOn previous, ["holidays: " <> err])
    let free =
            [ Event (LocalTime day midnight) (LocalTime (addDays 1 day) midnight) True name Nothing True
            | (day, name) <- sortOn fst (nub (national <> hoExtra holidays))
            , day >= fst (window today)
            , day < snd (window today)
            ]
        wanted = not (T.null (hoCountry holidays) && null (hoExtra holidays))
    loaded <- loadAccounts
    (events, accountErrors, anyAccount) <- case loaded of
        Left err -> pure (own previous, ["accounts.json: " <> T.pack err], agConfigured previous)
        Right [] -> pure ([], [], False)
        Right accounts -> do
            results <- forM accounts $ \account -> do
                result <- fetchAccount zone today account
                pure (either (\err -> Left (accountLabel account <> ": " <> err)) Right result)
            -- If nothing could be fetched, what was there before is better than nothing.
            pure (if null (rights results) then own previous else concat (rights results), lefts results, True)
    let errors = accountErrors <> holidayErrors
        -- The same event from two accounts (a calendar that is also one of
        -- GNOME's, say) is listed once.
        same a b = (evStart a, evEnd a, evAllDay a, evTitle a) == (evStart b, evEnd b, evAllDay b, evTitle b)
        -- A holiday that a calendar of holidays also has is listed once, as a holiday.
        alsoHoliday e = evAllDay e && any (\h -> localDay (evStart h) == localDay (evStart e) && T.toCaseFold (evTitle h) == T.toCaseFold (evTitle e)) free
    forM_ errors $ \err -> hPutStrLn stderr ("hasklets: calendar: " <> T.unpack err)
    pure
        Agenda
            { agEvents = filter (not . alsoHoliday) (nubBy same events) <> free
            , agErrors = errors
            , agConfigured = anyAccount || wanted
            , agLoaded = True
            , agHolidays = national
            , agHolidaysOn = fetchedOn
            }
  where
    own = filter (not . evHoliday) . agEvents

-- Holidays ------------------------------------------------------------------

data Holiday = Holiday Day Text Bool [Text] [Text]

instance FromJSON Holiday where
    parseJSON = withObject "holiday" $ \o ->
        Holiday <$> o .: "date" <*> o .: "localName" <*> o .:? "global" .!= True <*> o .:? "counties" .!= [] <*> o .:? "types" .!= []

-- | The public holidays of the country, and of the region if there is one,
-- for the years the days that are shown are in.
fetchHolidays :: Holidays -> Day -> IO (Either Text [(Day, Text)])
fetchHolidays holidays today = fmap concat . sequence <$> mapM year (nub (map yearOf [fst (window today), snd (window today)]))
  where
    yearOf day = let (y, _, _) = toGregorian day in y
    year y = do
        let url = "https://date.nager.at/api/v3/PublicHolidays/" <> T.pack (show y) <> "/" <> hoCountry holidays
        response <- http (Request "GET" url Nothing Nothing Nothing)
        pure $ case response of
            Left err -> Left err
            Right (200, body) -> case eitherDecodeStrict body of
                Right days -> Right [(day, name) | Holiday day name everywhere regions kinds <- days, null kinds || "Public" `elem` kinds, everywhere || hoRegion holidays `elem` regions]
                Left _ -> Left "unreadable answer from the server"
            Right (status, _)
                | status `elem` [204, 404] -> Left ("no holidays known for the country " <> hoCountry holidays)
                | otherwise -> Left (statusError status)

-- | The system's time zone; UTC on a system with none configured.
localZone :: IO TZ
localZone = either (\(_ :: IOException) -> utcTZ) id <$> try loadLocalTZ

fetchAccount :: TZ -> Day -> Account -> IO (Either Text [Event])
fetchAccount zone today account = case acProvider account of
    ICloud -> caldav "https://caldav.icloud.com/"
    Google -> hint <$> caldav ("https://www.google.com/calendar/dav/" <> acUser account <> "/events/")
    CalDav -> caldav (acUrl account)
    Gnome -> gnomeCalendars zone today
    IcsUrl -> do
        -- webcal:// is just https:// under another name.
        let url = maybe (acUrl account) ("https://" <>) (T.stripPrefix "webcal://" (acUrl account))
        response <- http (Request "GET" url Nothing Nothing Nothing)
        case response of
            Left err -> pure (Left err)
            Right (status, body)
                | status == 200 -> Right <$> resolve zone today Nothing (parseIcal (decode body))
                | otherwise -> pure (Left (statusError status))
  where
    auth = Just (acUser account, acPassword account)
    caldav base = do
        found <- discover auth base
        -- A URL that is not an account root is taken as the calendar itself.
        let calendars = case found of
                Right cs@(_ : _) -> cs
                _ -> [(base, Nothing)]
        results <- forM calendars $ \(url, tint) -> do
            objects <- query auth url today
            either (pure . Left) (fmap Right . resolve zone today tint . concatMap parseIcal) objects
        pure $ case (rights results, lefts results, found) of
            (events@(_ : _), _, _) -> Right (concat events)
            (_, _, Left err) -> Left err
            (_, err : _, _) -> Left err
            ([], [], _) -> Right []
    hint (Left err) = Left (err <> " — if Google rejects the app password, add the calendar's secret iCal address instead")
    hint ok = ok

-- CalDAV --------------------------------------------------------------------

-- | The calendars of an account that hold events, with their colors:
-- principal, then its calendar home, then the collections in it.
discover :: Maybe (Text, Text) -> Text -> IO (Either Text [(Text, Maybe RGB)])
discover auth base = do
    principal <- propfind base "0" "<d:current-user-principal/>" (href "current-user-principal")
    case principal of
        Left err -> pure (Left err)
        Right Nothing -> pure (Right [])
        Right (Just principalUrl) -> do
            home <- propfind principalUrl "0" "<c:calendar-home-set/>" (href "calendar-home-set")
            case home of
                Left err -> pure (Left err)
                Right Nothing -> pure (Right [])
                Right (Just homeUrl) ->
                    propfind
                        homeUrl
                        "1"
                        "<d:resourcetype/><d:displayname/><a:calendar-color/><c:supported-calendar-component-set/>"
                        (\url doc -> mapMaybe (calendar url) (named "response" doc))
  where
    propfind url depth props extract = do
        let body =
                "<d:propfind xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\" xmlns:a=\"http://apple.com/ns/ical/\"><d:prop>"
                    <> props
                    <> "</d:prop></d:propfind>"
        response <- http (Request "PROPFIND" url auth (Just depth) (Just body))
        pure $ case response of
            Left err -> Left err
            Right (status, bytes)
                | status == 207, Just doc <- parseXMLDoc (T.unpack (decode bytes)) -> Right (extract url doc)
                | status == 207 -> Left "unreadable answer from the server"
                | otherwise -> Left (statusError status)
    href name url doc = absolute url . text <$> listToMaybe (named name doc >>= named "href")
    calendar url response = do
        link <- listToMaybe (named "href" response)
        let components = mapMaybe (findAttrBy ((== "name") . qName)) (named "comp" response)
            isCalendar = not (null (named "resourcetype" response >>= named "calendar"))
        if isCalendar && (null components || "VEVENT" `elem` components)
            then Just (absolute url (text link), listToMaybe (named "calendar-color" response) >>= color . text)
            else Nothing

-- | The iCalendar objects of a calendar with events in the days that are
-- shown. The server is asked to expand repeating events; if it does not,
-- 'occurrences' does it here.
query :: Maybe (Text, Text) -> Text -> Day -> IO (Either Text [Text])
query auth url today = do
    let utcStamp d = T.pack (formatTime defaultTimeLocale "%Y%m%dT000000Z" d)
        range = "start=\"" <> utcStamp (addDays (-1) (fst (window today))) <> "\" end=\"" <> utcStamp (addDays 1 (snd (window today))) <> "\""
        body =
            "<c:calendar-query xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\">"
                <> "<d:prop><c:calendar-data><c:expand "
                <> range
                <> "/></c:calendar-data></d:prop>"
                <> "<c:filter><c:comp-filter name=\"VCALENDAR\"><c:comp-filter name=\"VEVENT\"><c:time-range "
                <> range
                <> "/></c:comp-filter></c:comp-filter></c:filter></c:calendar-query>"
    response <- http (Request "REPORT" url auth (Just "1") (Just body))
    pure $ case response of
        Left err -> Left err
        Right (status, bytes)
            | status == 207, Just doc <- parseXMLDoc (T.unpack (decode bytes)) -> Right (map text (named "calendar-data" doc))
            | status == 207 -> Left "unreadable answer from the server"
            | otherwise -> Left (statusError status)

-- | Every element with this local name, whatever its namespace prefix.
named :: String -> Element -> [Element]
named name = filterElementsName ((== name) . qName)

text :: Element -> Text
text = T.strip . T.pack . strContent

-- | A link from an answer, made absolute against the URL that was asked.
absolute :: Text -> Text -> Text
absolute base link
    | "http://" `T.isPrefixOf` link || "https://" `T.isPrefixOf` link = link
    | otherwise = origin <> (if "/" `T.isPrefixOf` link then link else "/" <> link)
  where
    (scheme, rest) = T.breakOn "://" base
    origin = scheme <> "://" <> T.takeWhile (/= '/') (T.drop 3 rest)

-- "#rrggbb" or "#rrggbbaa".
color :: Text -> Maybe RGB
color t = case T.unpack t of
    ('#' : r1 : r2 : g1 : g2 : b1 : b2 : _) -> (,,) <$> channel [r1, r2] <*> channel [g1, g2] <*> channel [b1, b2]
    _ -> Nothing
  where
    channel s = case readHex s of
        [(n, "")] -> Just (fromIntegral (n :: Int) / 255)
        _ -> Nothing

statusError :: Int -> Text
statusError status = case status of
    401 -> "wrong user or password (401)"
    403 -> "access denied (403)"
    404 -> "address not found (404)"
    _ -> "the server answered " <> T.pack (show status)

decode :: BS.ByteString -> Text
decode = TE.decodeUtf8With lenientDecode

-- GNOME Calendar ------------------------------------------------------------

{- | The events of the calendars of GNOME Calendar, which Evolution Data
Server keeps and hands out over D-Bus: those that are switched on there, each
in its color. Nothing is asked to any server from here, and no password is
needed: GNOME has the accounts.
-}
gnomeCalendars :: TZ -> Day -> IO (Either Text [Event])
gnomeCalendars zone today = do
    result <- try (try ask)
    pure $ case result of
        Right (Right events) -> events
        Right (Left (_ :: GError)) -> Left "GNOME Calendar does not answer"
        Left (e :: SomeException) -> Left ("GNOME Calendar: " <> T.takeWhile (/= '\n') (T.pack (show e)))
  where
    ask = do
        conn <- Gio.busGetSync Gio.BusTypeSession (Nothing :: Maybe Gio.Cancellable)
        -- The names carry a number that changes with the version.
        names <- call conn "org.freedesktop.DBus" "/org/freedesktop/DBus" "org.freedesktop.DBus" "ListActivatableNames" Nothing >>= fromGVariant
        let service prefix = find (\n -> prefix `T.isPrefixOf` n && T.all (`elem` ['0' .. '9']) (T.drop (T.length prefix) n)) (maybe [] (\(GVariantSinglet ns) -> ns) names)
        case (service "org.gnome.evolution.dataserver.Sources", service "org.gnome.evolution.dataserver.Calendar") of
            (Just sources, Just factory) -> do
                objects <- call conn sources "/org/gnome/evolution/dataserver/SourceManager" "org.freedesktop.DBus.ObjectManager" "GetManagedObjects" Nothing >>= fromGVariant
                let managed = maybe M.empty (\(GVariantSinglet m) -> m) objects :: M.Map GVariantObjectPath (M.Map Text (M.Map Text GVariant))
                found <- fmap concat . forM (concatMap M.elems (M.elems managed)) $ \props -> do
                    uid <- maybe (pure Nothing) fromGVariant (M.lookup "UID" props)
                    said <- maybe (pure Nothing) fromGVariant (M.lookup "Data" props)
                    pure [(u, calendarOf d) | Just u <- [uid], Just d <- [said], Just _ <- [calendarOf d]]
                events <- forM [(uid, tint) | (uid, Just tint) <- found] $ \(uid, tint) -> do
                    params <- toGVariant (GVariantSinglet (uid :: Text))
                    opened <- call conn factory "/org/gnome/evolution/dataserver/CalendarFactory" "org.gnome.evolution.dataserver.CalendarFactory" "OpenCalendar" (Just params) >>= fromGVariant
                    case opened of
                        Just (path, name) -> do
                            let iface = "org.gnome.evolution.dataserver.Calendar"
                            _ <- try (call conn name path iface "Open" Nothing) :: IO (Either GError GVariant)
                            asked <- toGVariant (GVariantSinglet range)
                            -- One calendar that does not answer does not take the others with it.
                            answer <- try (call conn name path iface "GetObjectList" (Just asked) >>= fromGVariant) :: IO (Either GError (Maybe (GVariantSinglet [Text])))
                            _ <- try (call conn name path iface "Close" Nothing) :: IO (Either GError GVariant)
                            case answer of
                                Right (Just (GVariantSinglet objects')) -> resolve zone today tint (concatMap parseIcal objects')
                                _ -> pure []
                        Nothing -> pure []
                pure (Right (concat events))
            _ -> pure (Left "Evolution Data Server is not installed")
    call conn name path iface method params =
        Gio.dBusConnectionCallSync conn (Just name) path iface method params Nothing [] 20000 (Nothing :: Maybe Gio.Cancellable)
    stamp d = T.pack (formatTime defaultTimeLocale "%Y%m%dT000000Z" d)
    range = "(occur-in-time-range? (make-time \"" <> stamp (addDays (-1) (fst (window today))) <> "\") (make-time \"" <> stamp (addDays 1 (snd (window today))) <> "\"))" :: Text
    -- What a source says of itself is a file of sections with keys. One
    -- with a [Calendar] section is a calendar: its color, unless it is
    -- switched off or not ticked in GNOME Calendar.
    calendarOf :: Text -> Maybe (Maybe RGB)
    calendarOf said =
        let keys = sections "" (T.lines said)
            get section key = lookup (section, key) keys
         in if any ((== "Calendar") . fst . fst) keys && get "Data Source" "Enabled" /= Just "false" && get "Calendar" "Selected" /= Just "false"
                then Just (get "Calendar" "Color" >>= color)
                else Nothing
    sections _ [] = []
    sections current (l : rest)
        | Just name <- T.stripPrefix "[" (T.strip l) >>= T.stripSuffix "]" = sections name rest
        | (key, value) <- T.breakOn "=" l, not (T.null value) = ((current, T.strip key), T.strip (T.drop 1 value)) : sections current rest
        | otherwise = sections current rest

-- HTTP ----------------------------------------------------------------------

data Request = Request
    { rqMethod :: Text
    , rqUrl :: Text
    , rqAuth :: Maybe (Text, Text)
    , rqDepth :: Maybe Text
    , rqBody :: Maybe Text
    }

{- | Runs curl and returns the HTTP status and the body. Everything, the
password included, goes to curl through its standard input as a config
file, never on its command line, where other users could see it.
-}
http :: Request -> IO (Either Text (Int, BS.ByteString))
http rq = do
    result <- try (run >>= evaluate)
    pure $ case result of
        Left e -> Left ("could not run curl: " <> T.pack (show (e :: IOException)))
        Right (ExitSuccess, out, _)
            | (body, status) <- BC.breakEnd (== '\n') out
            , Just (code, _) <- BC.readInt status ->
                Right (code, BS.dropEnd 1 body)
        Right (ExitSuccess, _, _) -> Left "unreadable answer from curl"
        Right (ExitFailure _, _, err) -> Left (T.strip (T.takeWhile (/= '\n') (decode err)))
  where
    config =
        T.unlines . catMaybes $
            [ Just ("url = " <> quoted (rqUrl rq))
            , Just ("request = " <> quoted (rqMethod rq))
            , (\(user, password) -> "user = " <> quoted (user <> ":" <> password)) <$> rqAuth rq
            , (\depth -> "header = " <> quoted ("Depth: " <> depth)) <$> rqDepth rq
            , (\body -> "data-binary = " <> quoted body) <$> rqBody rq
            , ("header = " <> quoted "Content-Type: application/xml; charset=utf-8") <$ rqBody rq
            , Just "location"
            , Just "max-time = 30"
            , Just "write-out = \"\\n%{http_code}\""
            ]
    quoted t = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t) <> "\""
    run =
        withCreateProcess
            (proc "curl" ["-sS", "-K", "-"]){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
            $ \stdin stdout stderr' process -> case (stdin, stdout, stderr') of
                (Just hin, Just hout, Just herr) -> do
                    BS.hPut hin (TE.encodeUtf8 config)
                    hClose hin
                    out <- BS.hGetContents hout
                    err <- BS.hGetContents herr
                    code <- waitForProcess process
                    pure (code, out, err)
                _ -> pure (ExitFailure 1, "", "no pipes")

-- From the file to the screen -------------------------------------------------

-- | Turns raw events into the ones to show: repeats expanded, times moved to
-- the system's zone, and only those touching the days that are shown.
resolve :: TZ -> Day -> Maybe RGB -> [RawEvent] -> IO [Event]
resolve local today calendarColor raw = do
    zones <- fmap (M.fromList . catMaybes) . forM (nub [z | Zoned z _ <- map reStart raw]) $ \name -> do
        -- GNOME writes them as "/freeassociation.sourceforge.net/Europe/Madrid".
        let plain = if "/" `T.isPrefixOf` name then T.intercalate "/" (drop 2 (T.splitOn "/" name)) else name
        loaded <- try (loadSystemTZ (T.unpack plain))
        pure $ case loaded of
            Right zone -> Just (name, zone)
            -- An unknown zone name: its times are read as local ones.
            Left (_ :: IOException) -> Nothing
    let toLocal reference wall = case reference of
            Utc _ -> utcToLocalTimeTZ local (localTimeToUTC utc wall)
            Zoned name _ | Just zone <- M.lookup name zones -> utcToLocalTimeTZ local (localTimeToUTCTZ zone wall)
            _ -> wall
        -- Occurrences replaced by another event (one with RECURRENCE-ID).
        replaced = [(reUid e, at) | e <- raw, Just at <- [reRecurrenceId e]]
        allDay e = case reStart e of
            DateOnly _ -> True
            _ -> False
        -- How long it lasts, in wall-clock terms; an all-day event with no end lasts a day.
        lasts e = case (reEnd e, reDuration e) of
            (Just end, _) -> diffLocalTime (wallClock end) (wallClock (reStart e))
            (_, Just d) -> d
            _ | allDay e -> nominalDay
            _ -> 0
        windowStart = LocalTime (fst (window today)) midnight
        windowEnd = LocalTime (snd (window today)) midnight
    pure
        [ Event start end (allDay e) (if T.null (reSummary e) then "(no title)" else reSummary e) calendarColor False
        | e <- raw
        , not (reCancelled e)
        , at <- occurrences (addDays 1 (snd (window today))) e
        , -- The original of a replaced occurrence is left out; the replacement stays.
        null (reRule e) || (reUid e, at) `notElem` replaced
        , let start = toLocal (reStart e) at
              end = toLocal (reStart e) (addLocalTime (lasts e) at)
        , end > windowStart || (start >= windowStart && end == start)
        , start < windowEnd
        ]

-- Drawing -------------------------------------------------------------------

-- | At most this many lines of text under the month.
maxLines :: Int
maxLines = 5

lineH :: Double
lineH = 22

-- | Where the page of the month starts and how tall it is.
monthY, monthH :: Double
monthY = 40
monthH = 168

-- | The card is as tall as the month and the lines under it (see
-- 'calendarLines').
calendarSize :: Double -> Int -> (Double, Double)
calendarSize gap n = (cardWidth, fitHeight gap (monthY + monthH + 14 + lineH * fromIntegral (max 1 n)))

data Row = DayLine String | EventLine Event | Note String | Problem Text

-- | How many lines the list under the month takes at this time.
calendarLines :: LocalTime -> Agenda -> Int
calendarLines now = length . rows now

-- The lines under the month: the upcoming events grouped by day, or a note
-- when there is nothing to list. Events that are over are left out.
rows :: LocalTime -> Agenda -> [Row]
rows now agenda = whole (take (maxLines - length problems) content) <> problems
  where
    -- A day cut off from its events says nothing.
    whole ls = case reverse ls of
        DayLine _ : before -> reverse before
        _ -> ls
    today = localDay now
    upcoming = sortOn evStart [e | e <- agEvents agenda, evEnd e > now || (evEnd e == evStart e && evStart e >= now)]
    -- An event that started on an earlier day is listed under today.
    dayOf e = max today (localDay (evStart e))
    label day
        | day == today = "Today"
        | day == addDays 1 today = "Tomorrow"
        | otherwise = formatTime defaultTimeLocale "%a %-e %b" day
    grouped = concat [DayLine (label day) : map EventLine (filter ((== day) . dayOf) upcoming) | day <- nub (map dayOf upcoming)]
    problems = map Problem (take 1 (agErrors agenda))
    content
        | not (agLoaded agenda) = [Note "Loading…"]
        | not (agConfigured agenda) = [Note "No calendars yet", Note "Right-click to add an account"]
        | null upcoming && null problems = [Note "Nothing coming up"]
        | otherwise = grouped

-- | @now@ is the current local time: events that are over are not listed.
renderCalendar :: Theme -> Double -> LocalTime -> Agenda -> Render ()
renderCalendar th gap now agenda = do
    let ls = rows now agenda
        (w, h) = calendarSize gap (length ls)
        pad = 18
        listY = monthY + monthH + 8
        -- The lines spread a little over the height there is.
        pitch = min (lineH * 1.3) ((h - listY - 6) / fromIntegral (max 1 (length ls)))
    card th (Rect 0.5 0.5 (w - 1) (h - 1))
    font th FontWeightNormal 12
    dim th
    moveTo pad 30
    showText (formatTime defaultTimeLocale "%B %Y" today)
    rightAligned (w - pad) 30 (formatTime defaultTimeLocale "%a %-e" today)
    month th (Rect pad monthY (w - 2 * pad) monthH) today (agEvents agenda)
    divider th (pad, listY - 2) (w - pad, listY - 2)
    forM_ (zip [0 :: Int ..] ls) $ \(i, l) -> do
        let y = listY + (pitch - lineH) / 2 + pitch * fromIntegral i
        case l of
            DayLine s -> do
                font th FontWeightBold 11
                dim th
                moveTo pad (y + 14)
                showText s
            Note s -> do
                dim th
                pangoLine th pad y (w - 2 * pad) 13 False (T.pack s)
            Problem err -> do
                rgba (critColor th) 1
                pangoLine th pad y (w - 2 * pad) 12 False err
            EventLine e -> do
                rgba (if evHoliday e then critColor th else fromMaybe (accentColor th) (evColor e)) 1
                newPath
                arc (pad + 4) (y + 8.5) 3.5 0 (2 * pi)
                fill
                font th FontWeightNormal 12
                dim th
                moveTo (pad + 15) (y + 13)
                showText (time e)
                ink th
                pangoLine th (pad + 68) (y + 1) (w - 2 * pad - 68) 13 False (evTitle e)
  where
    today = localDay now
    time e
        | evAllDay e = "all day"
        | localDay (evStart e) < today = "now"
        | otherwise = formatTime defaultTimeLocale "%H:%M" (evStart e)

{- | The page of a month, its weeks from Monday to Sunday: today in a ring,
the holidays in red, Saturdays and Sundays fainter, and under the number of
each day that has something a dot for each calendar it is in, in its color.
-}
month :: Theme -> Rect -> Day -> [Event] -> Render ()
month th (Rect x y w h) today events = do
    font th FontWeightNormal 10
    dim th
    forM_ (zip [0 :: Int ..] ["M", "T", "W", "T", "F", "S", "S" :: String]) $ \(c, name) ->
        centered (x + cell * (fromIntegral c + 0.5)) (y + 11) name
    forM_ [1 .. gregorianMonthLength year mo] $ \d -> do
        let day = fromGregorian year mo d
            at = offset + d - 1
            cx = x + cell * (fromIntegral (at `mod` 7) + 0.5)
            base = y + 20 + pitch * fromIntegral (at `div` 7) + pitch / 2 + 2
            free = day `elem` holidays
            marks = take 3 (fromMaybe [] (M.lookup day busy))
        when (day == today) $ do
            rgba (accentColor th) 1
            setLineWidth 1.4
            newPath
            arc cx (base - 4) 10.5 0 (2 * pi)
            stroke
        font th (if free || day == today then FontWeightBold else FontWeightNormal) 12
        if free
            then rgba (critColor th) 1
            else if at `mod` 7 >= 5 then dim th else ink th
        centered cx base (show d)
        forM_ (zip [0 :: Int ..] marks) $ \(i, tint) -> do
            rgba tint 1
            newPath
            arc (cx + 5 * (fromIntegral i - fromIntegral (length marks - 1) / 2)) (base + 5.5) 1.6 0 (2 * pi)
            fill
  where
    (year, mo, _) = toGregorian today
    first = fromGregorian year mo 1
    -- How many days of the week before go before the first.
    offset = (fromEnum (dayOfWeek first) + 6) `mod` 7
    weeks = (offset + gregorianMonthLength year mo + 6) `div` 7
    cell = w / 7
    pitch = (h - 22) / fromIntegral weeks
    holidays = [localDay (evStart e) | e <- events, evHoliday e]
    -- The days each event touches; one that ends at midnight does not
    -- touch the day that starts then.
    busy =
        M.fromListWith (\new old -> nub (old <> new)) $
            [ (day, [fromMaybe (accentColor th) (evColor e)])
            | e <- sortOn evStart events
            , not (evHoliday e)
            , let lastDay = if evEnd e > evStart e then localDay (addLocalTime (-1) (evEnd e)) else localDay (evStart e)
            , day <- [localDay (evStart e) .. lastDay]
            ]
