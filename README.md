# SkylighR

R client for the [Skylight](https://www.skylight.global/) GraphQL API, focused
on **near real-time** maritime data: the last 3 days, 1 day, 12 hours, 6 hours
and 2 hours. This is the window that is not yet available from Global Fishing
Watch.

> Status: early development. The core (authentication, requests and time
> windows) is in place. Functions for events, satellite detections, vessels,
> tracks and presence are being added.

## Installation

```r
# install.packages("remotes")
remotes::install_github("cornejotux/SkylighR")
```

## Authentication

Create an API key in the Skylight web app (*Profile > API Keys*) and store it
in your `~/.Renviron` file:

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

```r
sky_window("6h")   # last 6 hours
sky_window("3d")   # last 3 days
```

Supported periods: `"2h"`, `"6h"`, `"12h"`, `"1d"`, `"3d"`, or any number of
hours.

## Exploring the API

```r
sky_queries()   # lists the queries available to your account
```

## Planned

- `sky_events()`: fishing, rendezvous, speed range and area entry events.
- `sky_detections()`: satellite vessel detections (SAR, optical, VIIRS).
- `sky_vessels()`: vessel search and details.
- `sky_tracks()`: AIS tracks.
- `sky_presence()`: vessel presence in an area.
