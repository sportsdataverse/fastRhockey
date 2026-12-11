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
#> [1] "2026-12-11"
#> 
#> $startDate
#> [1] "2026-11-27"
#> 
#> $endDate
#> [1] "2026-12-22"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-11T00:00:00 2026-12-11T00:30:00            1800
#> 2  2026-12-11T00:30:00 2026-12-11T01:30:00            3600
#> 3  2026-12-11T01:30:00 2026-12-11T02:30:00            3600
#> 4  2026-12-11T02:30:00 2026-12-11T03:30:00            3600
#> 5  2026-12-11T03:30:00 2026-12-11T04:00:00            1800
#> 6  2026-12-11T04:00:00 2026-12-11T05:00:00            3600
#> 7  2026-12-11T05:00:00 2026-12-11T06:00:00            3600
#> 8  2026-12-11T06:00:00 2026-12-11T07:00:00            3600
#> 9  2026-12-11T07:00:00 2026-12-11T08:00:00            3600
#> 10 2026-12-11T08:00:00 2026-12-11T09:00:00            3600
#> 11 2026-12-11T09:00:00 2026-12-11T10:00:00            3600
#> 12 2026-12-11T10:00:00 2026-12-11T11:00:00            3600
#> 13 2026-12-11T11:00:00 2026-12-11T13:00:00            7200
#> 14 2026-12-11T13:00:00 2026-12-11T15:00:00            7200
#> 15 2026-12-11T15:00:00 2026-12-11T16:00:00            3600
#> 16 2026-12-11T16:00:00 2026-12-11T17:00:00            3600
#> 17 2026-12-11T17:00:00 2026-12-11T19:00:00            7200
#> 18 2026-12-11T19:00:00 2026-12-11T22:00:00           10800
#> 19 2026-12-11T22:00:00 2026-12-11T22:30:00            1800
#> 20 2026-12-11T22:30:00 2026-12-11T23:00:00            1800
#> 21 2026-12-11T23:00:00 2026-12-11T23:30:00            1800
#> 22 2026-12-11T23:30:00 2026-12-12T00:00:00            1800
#>                                                     title
#> 1                                              On The Fly
#> 2                                              On The Fly
#> 3                                              On The Fly
#> 4                                              On The Fly
#> 5                                              On The Fly
#> 6                                              On The Fly
#> 7                                              On The Fly
#> 8                                              On The Fly
#> 9                                              On The Fly
#> 10                                             On The Fly
#> 11                                             On The Fly
#> 12                                             On The Fly
#> 13                                               NHL Game
#> 14                                               NHL Game
#> 15 Never Offside with Julie & Cat - Ep 11 - Laila Edwards
#> 16                               NHL Tonight: First Shift
#> 17                                                NHL Now
#> 18                   Regular Season Hockey on NHL Network
#> 19                                             On The Fly
#> 20                                             On The Fly
#> 21                                             On The Fly
#> 22                                             On The Fly
#>                                                                              description
#> 1                                                                             On The Fly
#> 2                                                                             On The Fly
#> 3                                                                             On The Fly
#> 4                                                                             On The Fly
#> 5                                                                             On The Fly
#> 6                                                                             On The Fly
#> 7                                                                             On The Fly
#> 8                                                                             On The Fly
#> 9                                                                             On The Fly
#> 10                                                                            On The Fly
#> 11                                                                            On The Fly
#> 12                                                                            On The Fly
#> 13                       St. Louis Blues at Utah Mammoth on 12/10/2026 From Delta Center
#> 14 Boston Bruins at Tampa Bay Lightning on 12/10/2026 From Benchmark International Arena
#> 15                                Never Offside with Julie & Cat - Ep 11 - Laila Edwards
#> 16                                                              NHL Tonight: First Shift
#> 17                                                                               NHL Now
#> 18         New York Rangers at Detroit Red Wings on 12/11/2026 From Little Caesars Arena
#> 19                                                                            On The Fly
#> 20                                                                            On The Fly
#> 21                                                                            On The Fly
#> 22                                                                            On The Fly
#>            houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1     HOTF27R121026LVA            HD            LIVE      onthefly.png
#> 2     HOTF27R121026SOR            HD            LIVE      onthefly.png
#> 3      HOTF27R121026CC            HD                      onthefly.png
#> 4      HOTF27R121026CC            HD                      onthefly.png
#> 5      HOTF27R121026CC            HD                      onthefly.png
#> 6      HOTF27R121026CC            HD                      onthefly.png
#> 7      HOTF27R121026CC            HD                      onthefly.png
#> 8      HOTF27R121026CC            HD                      onthefly.png
#> 9      HOTF27R121026CC            HD                      onthefly.png
#> 10     HOTF27R121026CC            HD                      onthefly.png
#> 11     HOTF27R121026CC            HD                      onthefly.png
#> 12     HOTF27R121026CC            HD                      onthefly.png
#> 13  H120STLUTA12102026            HD                           nhl.png
#> 14  H120BOSTBL12102026            HD                           nhl.png
#> 15 HNHLNEVOFFSIDES3E11            HD                    nhlnetwork.png
#> 16   HNHLTFS27121126LV            HD            LIVE                  
#> 17     HNOW27R121126LV            HD            LIVE        nhlnow.png
#> 18  H180NYRDET12112026            HD            LIVE           nhl.png
#> 19    HOTF27R121126LVA            HD            LIVE      onthefly.png
#> 20    HOTF27R121126ACC            HD                      onthefly.png
#> 21    HOTF27R121126ACC            HD                      onthefly.png
#> 22    HOTF27R121126ACC            HD                      onthefly.png
#> 
# }
```
