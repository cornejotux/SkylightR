# SkylighR

R client for the [Skylight](https://www.skylight.global/) GraphQL API, focused
on **near real-time** maritime data: the last 3 days, 1 day, 12 hours, 6 hours
and 2 hours. This is the window that is not yet available from Global Fishing
Watch.

> Status: early development. Function names and outputs may still change.

## Installation

```r
# install.packages("remotes")
remotes::install_github("cornejotux/SkylighR")
```

## Authentication

You need a Skylight account. Create an API key in the Skylight web app
(*User Profile > API Keys > Create new API key*) and store it in your
`~/.Renviron` file (for example with `usethis::edit_r_environ()`):

```
SKYLIGHT_API_KEY=your-key-here
```

Restart R and check that it is available:

```r
library(SkylighR)
sky_has_key()
```

Never commit your API key to a repository.

## Time windows

Every data function takes a `period`: `"2h"`, `"6h"`, `"12h"`, `"1d"`, `"3d"`,
or a number of hours. The window ends now unless you pass `end`.

```r
sky_window("6h")
```

## Areas

Functions that take an `area` accept a bounding box
`c(xmin, ymin, xmax, ymax)` in longitude/latitude, an `sf` polygon, or a
GeoJSON polygon list.

```r
chile <- c(-76, -45, -70, -30)
```

### Predefined regions

Skylight includes a catalogue of regions: exclusive economic zones (EEZ),
territorial seas and marine protected areas. Instead of an `area`, you can
pass a `region`:

- an EEZ **MRGID** from Marine Regions (for example `8465` for Chile). The
  EEZ IDs returned by `gfwr::get_region_id(region_source = "EEZ")` are
  MRGIDs, so they work directly;
- a Skylight region ID, or a row from `sky_regions()` / `sky_region()`.

```r
sky_regions("Juan Fern")                         # search by name
coloane <- sky_region(name = "Francisco Coloane")  # one region
sky_region(wdpa_id = 97, name = "Juan Fern")       # by WDPA ID (needs a name)

sky_events("1d", region = 8465)                  # Chilean EEZ by MRGID
sky_presence("3d", region = coloane)             # vessels inside the MPA
```

Track and presence queries by `region` only work for regions up to
10,000 km². For larger regions (such as a full EEZ), use an `area`
polygon or bounding box.

## Functions

| Function | What it returns |
|---|---|
| `sky_events()` | Behaviour events: fishing, standard and dark rendezvous, speed range, area entries |
| `sky_detections()` | Satellite vessel detections: Sentinel-1 (SAR), Sentinel-2, Landsat, VIIRS |
| `sky_tracks()` | AIS track segments with activity (fishing, transiting, ...) and path geometry |
| `sky_presence()` | Vessels present in an area, with number of track segments and AIS positions |
| `sky_last_positions()` | Latest AIS position of each vessel seen in the window |
| `sky_vessels()` | Vessel identity: name, flag, type, gear, size, owner |
| `sky_regions()`, `sky_region()` | Predefined EEZs, territorial seas and marine protected areas |

## Examples

```r
library(SkylighR)
chile <- c(-76, -45, -70, -30)

# Fishing events in the last 12 hours
fishing <- sky_events("12h", "fishing_activity_history", area = chile)

# Satellite detections in the last 3 days (dark vessels have no MMSI)
det <- sky_detections("3d", area = chile)
dark <- det[is.na(det$vessel_mmsi), ]

# Vessels present in the last 6 hours, with their details
present <- sky_presence("6h", area = chile)
info <- sky_vessels(mmsi = present$mmsi)
present <- merge(present, info, by = "mmsi", all.x = TRUE)

# Snapshot of the last 2 hours
now <- sky_last_positions("2h", area = chile)

# Track of one vessel over the last day, as sf lines
track <- sky_tracks("1d", mmsi = present$mmsi[1], as_sf = TRUE)
plot(track["activity"])
```

## Notes and limitations

- A single search returns at most 10,000 records. If a query hits that
  limit you get a warning: use a shorter period or a smaller area.
- Tracks are returned as segments, not individual AIS positions. Each
  segment has a simplified path, a mean speed and the number of positions
  it contains.
- `sky_presence()` counts the track segments that intersect the area, so
  a segment that is only partly inside the area is counted in full.
- The `fishing` activity of track segments and the `fishing_activity_history`
  events come from different Skylight classifications and won't always
  match.
- Track and presence functions use queries from the Skylight web app that
  are not part of the public API documentation, so they may change without
  notice.
- Skylight data is stored for 540 days, but this package is designed for
  the most recent days. For historical analysis, use Global Fishing Watch.

## Disclaimer

Always check the results against the source and review the code before
using it in production.
