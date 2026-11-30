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
#> [1] "2026-11-30"
#> 
#> $startDate
#> [1] "2026-11-16"
#> 
#> $endDate
#> [1] "2026-12-13"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-11-30T01:00:00 2026-11-30T01:30:00            1800
#> 2  2026-11-30T01:30:00 2026-11-30T02:00:00            1800
#> 3  2026-11-30T02:00:00 2026-11-30T04:00:00            7200
#> 4  2026-11-30T04:00:00 2026-11-30T04:30:00            1800
#> 5  2026-11-30T04:30:00 2026-11-30T05:00:00            1800
#> 6  2026-11-30T05:00:00 2026-11-30T05:30:00            1800
#> 7  2026-11-30T05:30:00 2026-11-30T06:00:00            1800
#> 8  2026-11-30T06:00:00 2026-11-30T06:30:00            1800
#> 9  2026-11-30T06:30:00 2026-11-30T07:00:00            1800
#> 10 2026-11-30T07:00:00 2026-11-30T07:30:00            1800
#> 11 2026-11-30T07:30:00 2026-11-30T08:00:00            1800
#> 12 2026-11-30T08:00:00 2026-11-30T08:30:00            1800
#> 13 2026-11-30T08:30:00 2026-11-30T09:00:00            1800
#> 14 2026-11-30T09:00:00 2026-11-30T09:30:00            1800
#> 15 2026-11-30T09:30:00 2026-11-30T10:00:00            1800
#> 16 2026-11-30T10:00:00 2026-11-30T10:30:00            1800
#> 17 2026-11-30T10:30:00 2026-11-30T12:30:00            7200
#> 18 2026-11-30T12:30:00 2026-11-30T13:00:00            1800
#> 19 2026-11-30T13:00:00 2026-11-30T16:00:00           10800
#> 20 2026-11-30T16:00:00 2026-11-30T17:00:00            3600
#> 21 2026-11-30T17:00:00 2026-11-30T19:00:00            7200
#> 22 2026-11-30T19:00:00 2026-11-30T21:30:00            9000
#> 23 2026-11-30T21:30:00 2026-11-30T22:30:00            3600
#> 24 2026-11-30T22:30:00 2026-11-30T23:00:00            1800
#> 25 2026-11-30T23:00:00 2026-11-30T23:30:00            1800
#> 26 2026-11-30T23:30:00 2026-12-01T00:30:00            3600
#>                                   title
#> 1                            On The Fly
#> 2                            On The Fly
#> 3                              NHL Game
#> 4                            On The Fly
#> 5                            On The Fly
#> 6                            On The Fly
#> 7                            On The Fly
#> 8                            On The Fly
#> 9                            On The Fly
#> 10                           On The Fly
#> 11                           On The Fly
#> 12                           On The Fly
#> 13                           On The Fly
#> 14                           On The Fly
#> 15                           On The Fly
#> 16                           On The Fly
#> 17                             NHL Game
#> 18                          NHL Tonight
#> 19 Regular Season Hockey on NHL Network
#> 20             NHL Tonight: First Shift
#> 21                              NHL Now
#> 22                          NHL Tonight
#> 23      NHL Tonight With Bonus Coverage
#> 24                           On The Fly
#> 25                           On The Fly
#> 26       On The Fly With Bonus Coverage
#>                                                                                                                                                                                                                                  description
#> 1                                                                                                                                                                                                                                 On The Fly
#> 2                                                                                                                                                                                                                                 On The Fly
#> 3                                                                                                                                                                            Vancouver Canucks at Boston Bruins on 11/29/2026 From TD Garden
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
#> 17                                                                                                                                                                     Minnesota Wild at Chicago Blackhawks on 11/29/2026 From United Center
#> 18                                                                                                                                                                                                                               NHL Tonight
#> 19                                                                                                                                      NHL Monday Night Hockey: Ottawa Senators at Nashville Predators on 11/30/2026 From Bridgestone Arena
#> 20                                                                                                                                                                                                                  NHL Tonight: First Shift
#> 21                                                                                                                                                                                                                                   NHL Now
#> 22                                                                                                                                                                                                                               NHL Tonight
#> 23                                                     Takes you on the ice with live look-ins, breaking news, real-time scores, and expert analysis. NHL Veterans breakdown highlights and demo game situations. (Live with bonus coverage)
#> 24                                                                                                                                                                                                                                On The Fly
#> 25                                                                                                                                                                                                                                On The Fly
#> 26 Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1     HOTF27R112926CC            HD                      onthefly.png
#> 2     HOTF27R112926CC            HD                      onthefly.png
#> 3  H120VANBOS11292026            HD                           nhl.png
#> 4     HOTF27R112926CC            HD                      onthefly.png
#> 5     HOTF27R112926CC            HD                      onthefly.png
#> 6     HOTF27R112926CC            HD                      onthefly.png
#> 7     HOTF27R112926CC            HD                      onthefly.png
#> 8     HOTF27R112926CC            HD                      onthefly.png
#> 9     HOTF27R112926CC            HD                      onthefly.png
#> 10    HOTF27R112926CC            HD                      onthefly.png
#> 11    HOTF27R112926CC            HD                      onthefly.png
#> 12    HOTF27R112926CC            HD                      onthefly.png
#> 13    HOTF27R112926CC            HD                      onthefly.png
#> 14    HOTF27R112926CC            HD                      onthefly.png
#> 15    HOTF27R112926CC            HD                      onthefly.png
#> 16    HOTF27R112926CC            HD                      onthefly.png
#> 17 H120MINCHI11292026            HD                           nhl.png
#> 18 HNHLT27RS113026LVB            HD            LIVE    nhltonight.png
#> 19 H180OTTNSH11302026            HD            LIVE           nhl.png
#> 20  HNHLTFS27113026LV            HD            LIVE                  
#> 21    HNOW27R113026LV            HD            LIVE        nhlnow.png
#> 22  HNHLT27RS113026LV            HD            LIVE    nhltonight.png
#> 23  H60PHITOR11302026            HD            LIVE    nhltonight.png
#> 24   HOTF27R113026LVA            HD            LIVE      onthefly.png
#> 25   HOTF27R113026ACC            HD                      onthefly.png
#> 26  H60MTLUTA11302026            HD            LIVE      onthefly.png
#> 
# }
```
