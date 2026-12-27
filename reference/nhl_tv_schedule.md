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
#> [1] "2026-12-27"
#> 
#> $startDate
#> [1] "2026-12-13"
#> 
#> $endDate
#> [1] "2027-01-09"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-27T00:00:00 2026-12-27T01:00:00            3600
#> 2  2026-12-27T01:00:00 2026-12-27T02:00:00            3600
#> 3  2026-12-27T02:00:00 2026-12-27T03:00:00            3600
#> 4  2026-12-27T03:00:00 2026-12-27T04:00:00            3600
#> 5  2026-12-27T04:00:00 2026-12-27T05:00:00            3600
#> 6  2026-12-27T05:00:00 2026-12-27T06:00:00            3600
#> 7  2026-12-27T06:00:00 2026-12-27T07:00:00            3600
#> 8  2026-12-27T07:00:00 2026-12-27T08:00:00            3600
#> 9  2026-12-27T08:00:00 2026-12-27T09:00:00            3600
#> 10 2026-12-27T09:00:00 2026-12-27T10:00:00            3600
#> 11 2026-12-27T10:00:00 2026-12-27T11:00:00            3600
#> 12 2026-12-27T11:00:00 2026-12-27T12:00:00            3600
#> 13 2026-12-27T12:00:00 2026-12-27T13:00:00            3600
#> 14 2026-12-27T13:00:00 2026-12-27T15:30:00            9000
#> 15 2026-12-27T15:30:00 2026-12-27T18:00:00            9000
#> 16 2026-12-27T18:00:00 2026-12-27T20:30:00            9000
#> 17 2026-12-27T20:30:00 2026-12-27T23:00:00            9000
#> 18 2026-12-27T23:00:00 2026-12-28T00:00:00            3600
#>                                  title
#> 1       On The Fly With Bonus Coverage
#> 2                           On The Fly
#> 3                           On The Fly
#> 4                           On The Fly
#> 5                           On The Fly
#> 6                           On The Fly
#> 7                           On The Fly
#> 8                           On The Fly
#> 9                           On The Fly
#> 10                          On The Fly
#> 11                          On The Fly
#> 12                          On The Fly
#> 13                          On The Fly
#> 14 IIHF World Junior Championship Game
#> 15 IIHF World Junior Championship Game
#> 16 IIHF World Junior Championship Game
#> 17 IIHF World Junior Championship Game
#> 18                          On The Fly
#>                                                                                                                                                                                                                                  description
#> 1  Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#> 2                                                                                                                                                                                                                                 On The Fly
#> 3                                                                                                                                                                                                                                 On The Fly
#> 4                                                                                                                                                                                                                                 On The Fly
#> 5                                                                                                                                                                                                                                 On The Fly
#> 6                                                                                                                                                                                                                                 On The Fly
#> 7                                                                                                                                                                                                                                 On The Fly
#> 8                                                                                                                                                                                                                                 On The Fly
#> 9                                                                                                                                                                                                                                 On The Fly
#> 10                                                                                                                                                                                                                                On The Fly
#> 11                                                                                                                                                                                                                                On The Fly
#> 12                                                                                                                                                                                                                                On The Fly
#> 13                                                                                                                                                                                                                                On The Fly
#> 14                                                                                                                                                                                         Czechia at Latvia on 12/27/2026 From Rogers Place
#> 15                                                                                                                                                                                         Sweden at Slovakia on 12/27/2026 From WP Centrium
#> 16                                                                                                                                                                                     Norway at Switzerland on 12/27/2026 From Rogers Place
#> 17                                                                                                                                                                                         Finland at Germany on 12/27/2026 From WP Centrium
#> 18                                                                                                                                                                                                                                On The Fly
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1   H60UTALAK12262026            HD            LIVE      onthefly.png
#> 2    HOTF27R122626SOR            HD            LIVE      onthefly.png
#> 3     HOTF27R122626CC            HD                      onthefly.png
#> 4     HOTF27R122626CC            HD                      onthefly.png
#> 5     HOTF27R122626CC            HD                      onthefly.png
#> 6     HOTF27R122626CC            HD                      onthefly.png
#> 7     HOTF27R122626CC            HD                      onthefly.png
#> 8     HOTF27R122626CC            HD                      onthefly.png
#> 9     HOTF27R122626CC            HD                      onthefly.png
#> 10    HOTF27R122626CC            HD                      onthefly.png
#> 11    HOTF27R122626CC            HD                      onthefly.png
#> 12    HOTF27R122626CC            HD                      onthefly.png
#> 13    HOTF27R122626CC            HD                      onthefly.png
#> 14 H150CZELAT12272026            HD            LIVE    nhlnetwork.png
#> 15 H150SWESVK12272026            HD            LIVE    nhlnetwork.png
#> 16 H150NORSUI12272026            HD            LIVE    nhlnetwork.png
#> 17 H150FINGER12272026            HD            LIVE    nhlnetwork.png
#> 18   HOTF27R122726SOR            HD            LIVE      onthefly.png
#> 
# }
```
