# **NHL TV Schedule**

Returns the TV schedule for NHL games on a given date.

## Usage

``` r
nhl_tv_schedule(date = NULL)
```

## Arguments

- date:

  Character date in "YYYY-MM-DD" format. If NULL, returns current.

## Value

A named list of data frames: `broadcasts`.

**broadcasts**

|                   |           |                                             |
|-------------------|-----------|---------------------------------------------|
| col_name          | types     | description                                 |
| startTime         | character | Broadcast start time (UTC).                 |
| endTime           | character | Broadcast end time (UTC).                   |
| durationSeconds   | integer   | Broadcast duration in seconds.              |
| title             | character | Broadcast title.                            |
| description       | character | Broadcast description.                      |
| houseNumber       | character | Internal broadcast house number identifier. |
| broadcastType     | character | Type of broadcast.                          |
| broadcastStatus   | character | Broadcast status.                           |
| broadcastImageUrl | character | URL to the broadcast image.                 |

## Examples

``` r
# \donttest{
  try(nhl_tv_schedule())
#> $date
#> [1] "2026-12-23"
#> 
#> $startDate
#> [1] "2026-12-09"
#> 
#> $endDate
#> [1] "2027-01-06"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds       title
#> 1  2026-12-23T00:00:00 2026-12-23T00:30:00            1800  On The Fly
#> 2  2026-12-23T00:30:00 2026-12-23T01:30:00            3600  On The Fly
#> 3  2026-12-23T01:30:00 2026-12-23T02:30:00            3600  On The Fly
#> 4  2026-12-23T02:30:00 2026-12-23T03:30:00            3600  On The Fly
#> 5  2026-12-23T03:30:00 2026-12-23T04:00:00            1800  On The Fly
#> 6  2026-12-23T04:00:00 2026-12-23T05:00:00            3600  On The Fly
#> 7  2026-12-23T05:00:00 2026-12-23T06:00:00            3600  On The Fly
#> 8  2026-12-23T06:00:00 2026-12-23T07:00:00            3600  On The Fly
#> 9  2026-12-23T07:00:00 2026-12-23T08:00:00            3600  On The Fly
#> 10 2026-12-23T08:00:00 2026-12-23T09:00:00            3600  On The Fly
#> 11 2026-12-23T09:00:00 2026-12-23T10:00:00            3600  On The Fly
#> 12 2026-12-23T10:00:00 2026-12-23T11:00:00            3600  On The Fly
#> 13 2026-12-23T11:00:00 2026-12-23T12:00:00            3600  On The Fly
#> 14 2026-12-23T12:00:00 2026-12-23T13:00:00            3600  On The Fly
#> 15 2026-12-23T13:00:00 2026-12-23T14:00:00            3600  On The Fly
#> 16 2026-12-23T14:00:00 2026-12-23T15:00:00            3600  On The Fly
#> 17 2026-12-23T15:00:00 2026-12-23T17:00:00            7200    NHL Game
#> 18 2026-12-23T17:00:00 2026-12-23T19:00:00            7200    NHL Game
#> 19 2026-12-23T19:00:00 2026-12-23T20:00:00            3600 NHL Tonight
#> 20 2026-12-23T20:00:00 2026-12-23T21:00:00            3600 NHL Tonight
#> 21 2026-12-23T21:00:00 2026-12-23T22:00:00            3600 NHL Tonight
#> 22 2026-12-23T22:00:00 2026-12-24T00:00:00            7200    NHL Game
#>                                                                                description
#> 1                                                                               On The Fly
#> 2                                                                               On The Fly
#> 3                                                                               On The Fly
#> 4                                                                               On The Fly
#> 5                                                                               On The Fly
#> 6                                                                               On The Fly
#> 7                                                                               On The Fly
#> 8                                                                               On The Fly
#> 9                                                                               On The Fly
#> 10                                                                              On The Fly
#> 11                                                                              On The Fly
#> 12                                                                              On The Fly
#> 13                                                                              On The Fly
#> 14                                                                              On The Fly
#> 15                                                                              On The Fly
#> 16                                                                              On The Fly
#> 17 St. Louis Blues at Tampa Bay Lightning on 12/22/2026 From Benchmark International Arena
#> 18                   Vegas Golden Knights at Anaheim Ducks on 12/22/2026 From Honda Center
#> 19                                                                             NHL Tonight
#> 20                                                                             NHL Tonight
#> 21                                                                             NHL Tonight
#> 22          New Jersey Devils at New York Rangers on 12/22/2026 From Madison Square Garden
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    HOTF27R122226ACC            HD                      onthefly.png
#> 2    HOTF27R122226SOR            HD            LIVE      onthefly.png
#> 3     HOTF27R122226CC            HD                      onthefly.png
#> 4     HOTF27R122226CC            HD                      onthefly.png
#> 5     HOTF27R110526CC            HD                      onthefly.png
#> 6     HOTF27R122226CC            HD                      onthefly.png
#> 7     HOTF27R122226CC            HD                      onthefly.png
#> 8     HOTF27R122226CC            HD                      onthefly.png
#> 9     HOTF27R122226CC            HD                      onthefly.png
#> 10    HOTF27R122226CC            HD                      onthefly.png
#> 11    HOTF27R122226CC            HD                      onthefly.png
#> 12    HOTF27R122226CC            HD                      onthefly.png
#> 13    HOTF27R122226CC            HD                      onthefly.png
#> 14    HOTF27R122226CC            HD                      onthefly.png
#> 15    HOTF27R122226CC            HD                      onthefly.png
#> 16    HOTF27R122226CC            HD                      onthefly.png
#> 17 H120STLTBL12222026            HD                           nhl.png
#> 18 H120VGKANA12222026            HD                           nhl.png
#> 19  HNHLT27RS122326LV            HD            LIVE    nhltonight.png
#> 20  HNHLT27RS122326CC            HD                    nhltonight.png
#> 21  HNHLT27RS122326CC            HD                    nhltonight.png
#> 22 H120NJDNYR12222026            HD                           nhl.png
#> 
# }
```
