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
#> [1] "2026-12-31"
#> 
#> $startDate
#> [1] "2026-12-17"
#> 
#> $endDate
#> [1] "2027-01-14"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-31T00:00:00 2026-12-31T01:00:00            3600
#> 2  2026-12-31T01:00:00 2026-12-31T01:30:00            1800
#> 3  2026-12-31T01:30:00 2026-12-31T02:00:00            1800
#> 4  2026-12-31T02:00:00 2026-12-31T02:30:00            1800
#> 5  2026-12-31T02:30:00 2026-12-31T03:00:00            1800
#> 6  2026-12-31T03:00:00 2026-12-31T03:30:00            1800
#> 7  2026-12-31T03:30:00 2026-12-31T04:00:00            1800
#> 8  2026-12-31T04:00:00 2026-12-31T04:30:00            1800
#> 9  2026-12-31T04:30:00 2026-12-31T05:00:00            1800
#> 10 2026-12-31T05:00:00 2026-12-31T05:30:00            1800
#> 11 2026-12-31T05:30:00 2026-12-31T06:00:00            1800
#> 12 2026-12-31T06:00:00 2026-12-31T06:30:00            1800
#> 13 2026-12-31T06:30:00 2026-12-31T07:00:00            1800
#> 14 2026-12-31T07:00:00 2026-12-31T07:30:00            1800
#> 15 2026-12-31T07:30:00 2026-12-31T08:00:00            1800
#> 16 2026-12-31T08:00:00 2026-12-31T08:30:00            1800
#> 17 2026-12-31T08:30:00 2026-12-31T10:30:00            7200
#> 18 2026-12-31T10:30:00 2026-12-31T12:30:00            7200
#> 19 2026-12-31T12:30:00 2026-12-31T13:00:00            1800
#> 20 2026-12-31T13:00:00 2026-12-31T15:30:00            9000
#> 21 2026-12-31T15:30:00 2026-12-31T18:00:00            9000
#> 22 2026-12-31T18:00:00 2026-12-31T20:30:00            9000
#> 23 2026-12-31T20:30:00 2026-12-31T23:00:00            9000
#> 24 2026-12-31T23:00:00 2027-01-01T00:00:00            3600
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
#> 14                          On The Fly
#> 15                          On The Fly
#> 16                          On The Fly
#> 17                            NHL Game
#> 18                            NHL Game
#> 19                          On The Fly
#> 20 IIHF World Junior Championship Game
#> 21                         NHL Tonight
#> 22 IIHF World Junior Championship Game
#> 23      IIHF World Junior Championship
#> 24      On The Fly With Bonus Coverage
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
#> 14                                                                                                                                                                                                                                On The Fly
#> 15                                                                                                                                                                                                                                On The Fly
#> 16                                                                                                                                                                                                                                On The Fly
#> 17                                                                                                                                                              Toronto Maple Leafs at Los Angeles Kings on 12/30/2026 From Crypto.com Arena
#> 18                                                                                                                                                                  Buffalo Sabres at Florida Panthers on 12/30/2026 From Amerant Bank Arena
#> 19                                                                                                                                                                                                                                On The Fly
#> 20                                                                                                                                                                                     Switzerland at Latvia on 12/31/2026 From Rogers Place
#> 21                                                                                                                                                                                                                               NHL Tonight
#> 22                                                                                                                                                                                         Canada at Czechia on 12/31/2026 From Rogers Place
#> 23                                                                                                                                                                                    Sweden at United States on 12/31/2026 From WP Centrium
#> 24 Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1   H60TORLAK12302026            HD            LIVE      onthefly.png
#> 2    HOTF27R123026SOR            HD            LIVE      onthefly.png
#> 3     HOTF27R123026CC            HD                      onthefly.png
#> 4     HOTF27R123026CC            HD                      onthefly.png
#> 5     HOTF27R123026CC            HD                      onthefly.png
#> 6     HOTF27R123026CC            HD                      onthefly.png
#> 7     HOTF27R123026CC            HD                      onthefly.png
#> 8     HOTF27R123026CC            HD                      onthefly.png
#> 9     HOTF27R123026CC            HD                      onthefly.png
#> 10    HOTF27R123026CC            HD                      onthefly.png
#> 11    HOTF27R123026CC            HD                      onthefly.png
#> 12    HOTF27R123026CC            HD                      onthefly.png
#> 13    HOTF27R123026CC            HD                      onthefly.png
#> 14    HOTF27R123026CC            HD                      onthefly.png
#> 15    HOTF27R123026CC            HD                      onthefly.png
#> 16    HOTF27R123026CC            HD                      onthefly.png
#> 17 H120TORLAK12302026            HD                           nhl.png
#> 18 H120BUFFLA12302026            HD                           nhl.png
#> 19    HOTF27R123026CC            HD                      onthefly.png
#> 20 H150SUILAT12312026            HD            LIVE    nhlnetwork.png
#> 21  HNHLT27RS123126LV            HD            LIVE    nhltonight.png
#> 22 H150CANCZE12312026            HD            LIVE    nhlnetwork.png
#> 23 H150SWEUSA12312026            HD            LIVE    nhlnetwork.png
#> 24  H60NYRDAL12312026            HD            LIVE      onthefly.png
#> 
# }
```
