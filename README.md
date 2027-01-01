# hasklets

Desktop widgets for Wayland, written in Haskell with GTK 4 and cairo. They
sit on the desktop, above the wallpaper and below the windows, on any
compositor with wlr-layer-shell; made to go with
[rivermonad](https://github.com/prietus/rivermonad) and
[waymobar](https://github.com/prietus/waymobar).

![hasklets on a rivermonad desktop: CPU, memory and network, the batteries with the fan and a pair of AirPods, disks and the weather with the week ahead, under waymobar and over the bgmonad wallpaper](docs/desktop.png)

*The meter of the music card moves to what is playing; a click on it changes it for the next one.*

![The MPD card playing a song while its meter is clicked through the seven kinds: two dials with a needle, the crossed needles, the history of the loudness, the spectrum in bars, the mirrored bars, the curve and the segments of each channel](docs/meters.gif)

* **Weather**: current conditions, high and low, and the next six hours,
  from [Open-Meteo](https://open-meteo.com) (no API key) or from your own
  wtr server (Apple's WeatherKit)
* **Weather, with forecast** (`forecast`, hidden by default): the same, plus
  the week ahead and the temperature of the next 24 hours as a curve
* **Weather, full** (`weather-full`, hidden by default): a taller card with
  the weather now, the curve of the next 24 hours, ten days ahead with their
  chance of rain and their range of temperatures, and tiles for what it feels
  like, humidity, wind, rain, UV, pressure, visibility, clouds, sun and moon;
  the days beyond the week and the tiles need a wtr server (its `detail` view)
* **CPU, memory and network**: two ring gauges, with every core, the
  temperature and the speed of the processor around the first and the swap
  and the gigabytes in use around the second, and a minute of upload and
  download history with its highest marked, read from `/proc` and `/sys`
* **Media player**: cover art, title, artist, progress and previous /
  play-pause / next buttons for any MPRIS player, over D-Bus
* **Disks**: a ring for the disk your home directory is on, split into the
  four folders or files that take the most space in it (measured with `du`
  every ten minutes); the model of the drive and how warm it is; what is
  being read from the drives and written to them, with the last minute of
  both as a chart; and a bar with the used and total space of every other
  real filesystem
* **Processes**: the ones using the most CPU, with their memory
* **Calendar**: the month, with the holidays in red and a dot under each
  day that has something, and what comes next under it; the events come
  from GNOME Calendar, iCloud, Google, any CalDAV server or an iCal
  address, and the public holidays are those of where you live
* **Journal** (`journal`, hidden by default): what is new in the systemd
  journal, instead of the journal itself
* **Backups** (`luna`, hidden by default): what
  [Luna](https://github.com/prietus/luna) says about your Borg repositories:
  how much they hold as a ring with a piece for each of the largest ones,
  how that is shared out between the places they are kept in, and the backup
  that is running, has failed or comes next. It needs Luna 0.1.3 or newer
* **Music server** (`mpd` and `mopidy`, hidden by default): what an
  [MPD](https://www.musicpd.org) or a [Mopidy](https://mopidy.com) server is
  playing, asked to the server itself, so no player has to be open: cover,
  edition, format of the audio, outputs and the queue. Click the bar to move
  in the song or a song of the queue to play it, switch shuffle and repeat,
  and turn the wheel for the volume
* **Clock** (`clock`, hidden by default): the time and the date, half as
  tall as the other cards, in four looks: large figures, a dial with its
  hands, tiles as in a flip clock, or a ring each for hours, minutes and
  seconds. A click on the card brings the next look
* **Batteries** (`battery`, hidden by default): how much is left in the
  battery of a laptop, with the watts that go in or out of it, the time it
  has left or takes to fill, the energy it holds and how much of its
  capacity it keeps; the power the processor draws, charted as it
  changes, with the power profile (on AMD processors with graphics, and on
  Intel ones where the energy count can be read); how fast the fans turn,
  where they say so; and how much is left in
  those of the mice, keyboards, headphones and controllers that say so,
  Bluetooth ones included, as [UPower](https://upower.freedesktop.org) knows
  them; and in each earbud and the case of AirPods and Beats, which say it
  their own way: while some are connected, the Bluetooth adapter listens to
  what they broadcast for a few seconds every minute
* five themes: dark, light, Nord, Gruvbox and a translucent glass look
* configured with a JSON file that is reloaded when it changes, or from a
  settings window (right-click any widget)
* gi-gtk4 and [gtk4-layer-shell](https://github.com/wmww/gtk4-layer-shell);
  everything is drawn with cairo and pango

## Build

```sh
sudo pacman -S gtk4 gtk4-layer-shell gobject-introspection curl   # plus ghc and cabal-install
cd hasklets
cabal install --installdir ~/.local/bin
```

The first build compiles the GTK bindings and takes a while. `curl` is used
at run time for the weather, the calendars and cover art served over HTTP,
and `upower` for the batteries widget, with `bluetoothctl` (bluez-utils)
and `busctl` (systemd) for the earbuds in it.

Start it from your rivermonad config:

```haskell
startupHook = spawnOnce "hasklets"
```

On other compositors, run `hasklets` from their autostart.

## Configuration

`hasklets` reads `~/.config/hasklets/config.json`, creating it with the
defaults the first time. The file is watched: save it and the widgets
rearrange themselves, without restarting and without losing the history of
the charts. If it does not parse, the error goes to stderr and the previous
configuration is kept.

```json
{
  "theme": "mocha",
  "scale": 1,
  "corner": "top-left",
  "margin": 24,
  "gap": 14,
  "columns": [["weather","system","mpris"],["disks","processes"]],
  "weather": {"latitude":40.42,"longitude":-3.70,"name":"Madrid","provider":"open-meteo"},
  "processes": {"rows":5}
}
```

| Field | Default | |
|---|---|---|
| `theme` | `"mocha"` | see [Themes](#themes) |
| `scale` | `1` | size of the widgets, 0.5 to 3: `1.25` makes them a quarter bigger |
| `corner` | `"top-left"` | or `"top-right"`, `"bottom-left"`, `"bottom-right"` |
| `opacity` | the theme's | how opaque the cards are, 0 to 1 (the themes use about 0.92). Lower it, to `0.6` say, for glass cards on a compositor that blurs what is behind them, like [river-fx](https://github.com/prietus/river-fx) |
| `accent` | the theme's | a colour, `"#89b4fa"` say, in place of the theme's accent (charts and their values), to match the rest of the desktop |
| `margin` | `24` | distance from the screen edges, in logical pixels |
| `gap` | `14` | space between widgets |
| `columns` | see above | columns from left to right, each a list of `weather`, `forecast`, `weather-full`, `system`, `mpris`, `disks`, `processes`, `calendar`, `journal`, `luna`, `mpd`, `mopidy`, `battery`, `clock`; a widget that is not listed is hidden |
| `positions` | `{}` | widgets dragged out of their column, as `{"disks": [640, 300]}`: the distance from the two edges of the corner, in logical pixels |
| `weather.name` | `"Madrid"` | title of the weather widget |
| `weather.latitude`, `weather.longitude` | `40.42`, `-3.70` | forecast location; sent to the weather provider |
| `weather.provider` | `"open-meteo"` | or `"wtr"`: a wtr server (WeatherKit) at `weather.url`, with the token of `~/.config/wtr/api_token`; it has no hourly forecast, so the widget shows the next six days instead of the next six hours |
| `weather.rain` | `true` | rain falls over the weather cards while it rains; `false` keeps them still |
| `processes.rows` | `5` | processes shown, 1 to 10 |
| `clock.style` | `"digital"` | the look of the clock: `digital`, `analog`, `flip` or `rings`; a click on the card changes it |
| `battery.units` | `0` | how tall the batteries card is, in quarters of its width, 1 to 8: it then stays that tall when earbuds or a mouse come and go, and shows what fits (the figures of the laptop's battery go first). `0` makes it as tall as what it shows |
| `journal.rows` | `4` | messages the journal card has room for, 1 to 8 |
| `calendar.holidays` | none | the public holidays the calendar lists: see [Calendar](#calendar) |
| `mpd.host`, `mpd.port` | `"localhost"`, `6600` | the MPD server of the `mpd` widget |
| `mopidy.host`, `mopidy.port`, `mopidy.http` | `"localhost"`, `6600`, `6680` | the Mopidy server of the `mopidy` widget: its MPD protocol (the Mopidy-MPD extension) and its web API, where the covers come from |
| `mpd.queue`, `mopidy.queue` | `1` | songs of the queue listed after the one playing, 1 to 10; the card grows to hold them |
| `mpd.levels` | `0` | the port of an [mpdvu](https://github.com/prietus/mpdvu) running next to the MPD server (`6601`), for a VU meter of what is playing; `0` for none |
| `mpd.meter` | `"vu"` | what that meter is: `"vu"` for the level of each channel in segments, `"needles"` for two dials with a needle, like those of a tape deck, `"crossed"` for one dial where the two needles cross, `"history"` for the loudness of the last seconds, and for the bands of frequencies, which take mpdvu 0.2.0, `"spectrum"` (a bar for each), `"mirror"` (bars that grow from the middle) or `"curve"`; and `"scope"` for the stereo image, the left channel drawn against the right as a goniometer does, with how alike the two are under it, which takes an mpdvu or a mopivu that sends it. A click on the meter of the card changes it for the next one |
| `mopidy.goodies` | `true` | use [mopidy-goodies](https://github.com/prietus/mopidy-goodies) where the Mopidy server has it: the card then shows the format that really reaches the DAC, whether the path is bit-perfect, and the label, catalogue number and country of the album; `false` never asks for it |
| `mopidy.levels`, `mopidy.meter` | `0`, `"vu"` | the same for the Mopidy card, with the port of a mopivu running next to the Mopidy server (`6601`), which speaks like mpdvu. The `"vu"` and `"spectrum"` that `mopidy.levels` took before still work, as that port with that meter |

Missing fields take their default.

### Themes

![The five themes: mocha, latte, nord, gruvbox and glass](docs/themes.png)

| `theme` | |
|---|---|
| `mocha` | Catppuccin Mocha: dark and flat, thin ring gauges (the default) |
| `latte` | Catppuccin Latte: the light counterpart |
| `nord` | Nord colors, squarer cards, arc gauges and bar charts |
| `gruvbox` | Gruvbox colors, nearly square corners, monospace text, bar charts |
| `glass` | translucent dark cards with large corners and arc gauges |

A theme is a record in `app/Theme.hs` with the colors, the corner radius,
the font and the style of gauges and charts; adding one is adding a record
to the `themes` list.

The themes use the [Inter](https://rsms.me/inter/) font (`inter-font` on
Arch), except the one in monospace; without it they are drawn in the
system's default font.

### Calendar

The calendar widget is hidden until it is added to a column. Its accounts
are not in `config.json` but in `~/.config/hasklets/accounts.json`, a file
only its owner can read, because they hold passwords; add them from the
settings window, or by hand:

```json
{"calendars": [
  {"provider": "icloud", "user": "me@icloud.com", "password": "abcd-efgh-ijkl-mnop"},
  {"provider": "google", "user": "me@gmail.com", "password": "abcdefghijklmnop"},
  {"provider": "caldav", "url": "https://cloud.example.org/remote.php/dav/", "user": "me", "password": "..."},
  {"provider": "ics", "url": "https://example.org/calendar.ics"},
  {"provider": "gnome"}
]}
```

| `provider` | |
|---|---|
| `icloud` | every calendar of the account, with an [app-specific password](https://support.apple.com/102654) |
| `google` | the main calendar of the account, with an [app password](https://support.google.com/accounts/answer/185833); if Google rejects it, use the calendar's "secret address in iCal format" as an `ics` account |
| `caldav` | every calendar of an account on any CalDAV server (Nextcloud, Fastmail, Radicale...) |
| `ics` | a read-only iCal address; no user or password |
| `gnome` | the calendars of GNOME Calendar that are ticked there, in their colors; they are asked to Evolution Data Server over D-Bus, so no user or password, and nothing is fetched from here |

Passwords reach `curl` through its standard input, never on its command
line. Events are fetched every ten minutes. Repeating events are expanded
for daily, weekly, monthly and yearly rules; the rarer parts of a rule
(`BYMONTHDAY`, `BYSETPOS`...) are ignored.

The card shows the current month and, under it, what comes in the next
two weeks. An event that two accounts have is listed once.

The calendar also marks the public holidays, in red, once `config.json` says where you live:

```json
"calendar": {"holidays": {
  "country": "ES",
  "region": "ES-AN",
  "extra": {"2026-12-07": "Constitución (moved)", "2027-04-14": "Miércoles de Feria"}
}}
```

| | |
|---|---|
| `country` | the two letters of the country, whose holidays come from [Nager.Date](https://date.nager.at) (no API key), asked once a day; empty for none |
| `region` | the code of a part of the country with holidays of its own (`ES-AN`, `DE-BY`, `US-CA`), as Nager.Date writes it; empty for only those of the whole country |
| `extra` | days of your own, each with its name: those of a town, which no service knows, or one that falls on a Sunday and is moved to the Monday |

With only `extra` nothing is asked to anybody. The holidays need no
account, and are not in the settings window.

### Journal

The journal widget is hidden until it is added to a column. A day of logs is
thousands of lines, nearly all of them the same few messages over and over,
so the card does not show the log: it groups the warnings and errors by who
logged them and by the shape of the message (its text without the numbers),
and gives a row to

* a message whose shape was first seen in the last 24 hours, with a full dot
  and its source in bold: a warning that has been coming for longer than
  that is known noise, and only counts in the total at the bottom;
* an error, a crash (`coredump`) or anything worse, new or not; one that
  keeps coming back has a hollow dot.

Each row has how many times the message was logged in the last day and how
long ago the last one was. Above them, a bar for every minute of the last
hour: as tall as the lines logged in it (on a logarithmic scale) and
coloured when one of them belongs to a row. Below, the units systemd has as
failed. With nothing to show, the card shrinks to the chart.

GDM logs under its own name, `gdm-wayland-session`, everything the session
writes to its standard output: the compositor and whatever it starts. Such a
line is given to the program it begins with (`waymobar: ...`) when there is
one.

It reads `journalctl`, and what is known comes from the last week of the
journal itself, so nothing is stored. To see the system's messages and not
only your own, your user has to be in the `wheel`, `adm` or
`systemd-journal` group.

### Placing widgets by hand

Drag a widget with the left button to put it anywhere on the screen. It
leaves its column and lands on a grid: columns a widget and a space apart,
and rows a quarter of that. Every widget is as tall as a whole number of
rows (four make a square), so however they are grouped they line up, with
the same space between them all. The place is saved in `positions`; the
settings window has a button that puts every dragged widget back in its
column. This needs a compositor with layer-shell.

### Settings window

`hasklets --config`, or a right-click on any widget, opens a window that
edits the same file: move widgets between columns or hide them, choose the
theme, the size, the corner and the spacing, add calendar accounts, look up the coordinates of a place by name (through
Open-Meteo's geocoding service) and set the number of processes. *Apply*
saves, and the running widgets pick the change up.

To have it float on rivermonad:

```haskell
myManageHook = composeOne
  [ appId =? "dev.hasklets.Settings" -?> doCenterFloat ]
```

## Development

Each widget is a module in `app/` with a loop that fetches its data on its
own thread and a `Render ()` that draws it; `Main.hs` puts them in the
window according to the configuration, `Draw.hs` has the shared drawing
primitives (card, gauge, sparkline, text) and `Theme.hs` the themes they
are styled with.
