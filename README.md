# SkylightR

R client for the [Skylight](https://www.skylight.global/) API, focused on
**near real-time** maritime data: the last 3 days, 1 day, 12 hours, 6 hours
and 2 hours. This is the window that is not yet available from Global Fishing
Watch.

SkylightR mirrors the interface of [`gfwr`](https://github.com/GlobalFishingWatch/gfwr),
the Global Fishing Watch R package: same function roles, same main arguments
and the same output columns where possible, so `gfwr` code can be adapted
with few changes.

> Status: early development. Function names and outputs may still change.

## Installation

```r
# install.packages("remotes")
remotes::install_github("cornejotux/SkylightR")
```

## Authentication

You need a Skylight account. Create an API key in the Skylight web app
(*User Profile > API Keys > Create new API key*) and add it to your
`~/.Renviron` file (for example with `usethis::edit_r_environ()`):

```
SKYLIGHT_API_KEY=your-skylight-key
GFW_TOKEN=your-gfw-token   # optional: only for RFMOs and MPAs by WDPA ID
```

Restart R. Never commit your keys to a repository.

## Equivalence with gfwr

| gfwr | SkylightR | Notes |
|---|---|---|
| `gfw_auth()` | `sky_auth()` | Reads `SKYLIGHT_API_KEY` |
| `gfw_regions()` | `sky_regions()` | EEZ, MPA and territorial seas (`"TW"`) |
| `gfw_region_id()` | `sky_region_id()` | EEZ codes are MRGIDs, as in `gfwr`; MPAs by name |
| `gfw_event()` | `sky_event()` | Same main arguments and core columns, flat output |
| `gfw_vessel_info()` | `sky_vessel_info()` | One flat table instead of a list of tables |
| `gfw_ais_presence()` | `sky_ais_presence()` | Same columns; computed from track segments (approximate) |
| `gfw_ais_fishing_hours()` | `sky_ais_fishing_hours()` | Same columns; Skylight's fishing classification |
| `gfw_sar_vessel_detections()` | `sky_sar_vessel_detections()` | Same columns; `matched` replaces `filter_by` |
| `gfw_event_stats()`, `gfw_last_report()` | — | Not available |
| — | `sky_tracks()` | AIS track segments with activity and path |
| — | `sky_last_positions()` | Latest AIS position of each vessel |
| — | `sky_region_geometry()`, `sky_gfw_region_geometry()` | Region outlines as `sf` |

Event types:

| gfwr | SkylightR |
|---|---|
| `FISHING`, `ENCOUNTER`, `PORT_VISIT` | Same names |
| `LOITERING`, `GAP` | Not available |
| — | `DARK_ENCOUNTER`, `SPEED_RANGE`, `AOI_VISIT`, `SAR`, `OPTICAL`, `VIIRS` |

The full equivalence, including arguments and output columns, is in the
package help: `?gfwr_equivalents`.

### What is the same and what changes

- `start_date` and `end_date` work as in `gfwr` and also accept times
  (`"2026-12-15 06:00"`, UTC). When `start_date` is not given, `period`
  (`"2h"`, `"6h"`, `"12h"`, `"1d"`, `"3d"`) sets a window ending now.
- `region` and `region_source` work as in `gfwr`. `region_source` is optional
  when it can be guessed: a number is an EEZ MRGID, an `sf` object or a
  bounding box `c(xmin, ymin, xmax, ymax)` is a user shape.
- `vessels` takes MMSI numbers instead of GFW vessel IDs.
- Outputs are flat data frames: no list columns.

## Regions

```r
sky_region_id("Chile", "EEZ")             # MRGID 8465, same as gfwr
sky_region_id("Francisco Coloane", "MPA")
sky_regions("MPA", name = "Juan Fern")
```

Regions that Skylight does not have, **RFMOs** and **MPAs given by WDPA ID**
(the MPA codes used by `gfwr`), are downloaded from the Global Fishing Watch
API and sent to Skylight as polygons. This needs a `GFW_TOKEN`.

```r
sky_event("FISHING", period = "12h", region = "SPRFMO", region_source = "RFMO")
sky_event("SAR", period = "3d", region = 555745302, region_source = "MPA")
```

Any `sf` polygon also works, for example one from `gfwr`, `mregions2`,
`wdpar` or your own shapefile.

## Examples

```r
library(SkylightR)

# Fishing events in the Chilean EEZ in the last 12 hours
fishing <- sky_event("FISHING", period = "12h", region = 8465, region_source = "EEZ")

# Encounters of Chinese-flagged vessels between two dates
enc <- sky_event("ENCOUNTER", start_date = "2026-12-13", end_date = "2026-12-15",
                 flags = "CHN")

# Dark vessels: radar detections without AIS in an MPA
sar <- sky_event("SAR", period = "3d", region = "Francisco Coloane",
                 region_source = "MPA")
dark <- sar[is.na(sar$vessel_ssvid), ]

# Vessel presence and fishing hours on a 0.1 degree grid
presence <- sky_ais_presence(temporal_resolution = "HOURLY", period = "6h",
                             region = "Francisco Coloane", region_source = "MPA")
fishing_hours <- sky_ais_fishing_hours(period = "3d", region = 8465,
                                       group_by = "FLAG")

# SAR detections not matched to AIS, per cell
dark_grid <- sky_sar_vessel_detections(period = "3d", region = 8465, matched = FALSE)

# Vessel identity
sky_vessel_info("STRIKER")
sky_vessel_info(mmsi = unique(fishing$vessel_ssvid))

# Tracks and latest positions
track <- sky_tracks(vessels = 503081880, period = "3d", as_sf = TRUE)
now <- sky_last_positions(period = "2h", region = 8465)
```

## Notes and limitations

- Presence and fishing hours are **computed by SkylightR** from AIS track
  segments, because Skylight does not provide gridded data. Each segment's
  duration is spread over the points of its simplified path. Results are an
  approximation and will differ from GFW's.
- Skylight's fishing classification is not GFW's apparent fishing model.
- A single search returns at most 10,000 records. You get a warning when a
  query hits that limit.
- Track searches by area only work for areas up to 10,000 km² (1,000 km²
  for windows longer than 1 day). For larger regions SkylightR finds the
  vessels present first and then downloads their tracks: this is slower and
  limited to the 1,000 most active vessels per part of the region.
- Skylight only accepts simple polygons. Multipolygons are split and queried
  part by part, and detailed outlines are simplified for the query; results
  are clipped to the real outline.
- Regions that cross the antimeridian (180°) may not be handled correctly.
- Tracks, presence and regions use Skylight queries that are not part of its
  public API documentation, so they may change without notice.

## Disclaimer

Always check the results against the source and review the code before
using it in production.
