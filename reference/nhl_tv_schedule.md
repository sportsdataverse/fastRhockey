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
#> [1] "2026-12-22"
#> 
#> $startDate
#> [1] "2026-12-08"
#> 
#> $endDate
#> [1] "2027-01-04"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-22T00:00:00 2026-12-22T01:00:00            3600
#> 2  2026-12-22T01:00:00 2026-12-22T01:30:00            1800
#> 3  2026-12-22T01:30:00 2026-12-22T02:00:00            1800
#> 4  2026-12-22T02:00:00 2026-12-22T02:30:00            1800
#> 5  2026-12-22T02:30:00 2026-12-22T03:00:00            1800
#> 6  2026-12-22T03:00:00 2026-12-22T03:30:00            1800
#> 7  2026-12-22T03:30:00 2026-12-22T04:00:00            1800
#> 8  2026-12-22T04:00:00 2026-12-22T04:30:00            1800
#> 9  2026-12-22T04:30:00 2026-12-22T05:00:00            1800
#> 10 2026-12-22T05:00:00 2026-12-22T05:30:00            1800
#> 11 2026-12-22T05:30:00 2026-12-22T06:00:00            1800
#> 12 2026-12-22T06:00:00 2026-12-22T06:30:00            1800
#> 13 2026-12-22T06:30:00 2026-12-22T07:00:00            1800
#> 14 2026-12-22T07:00:00 2026-12-22T07:30:00            1800
#> 15 2026-12-22T07:30:00 2026-12-22T08:00:00            1800
#> 16 2026-12-22T08:00:00 2026-12-22T08:30:00            1800
#> 17 2026-12-22T08:30:00 2026-12-22T09:00:00            1800
#> 18 2026-12-22T09:00:00 2026-12-22T09:30:00            1800
#> 19 2026-12-22T09:30:00 2026-12-22T10:00:00            1800
#> 20 2026-12-22T10:00:00 2026-12-22T10:30:00            1800
#> 21 2026-12-22T10:30:00 2026-12-22T11:00:00            1800
#> 22 2026-12-22T11:00:00 2026-12-22T11:30:00            1800
#> 23 2026-12-22T11:30:00 2026-12-22T12:00:00            1800
#> 24 2026-12-22T12:00:00 2026-12-22T14:00:00            7200
#> 25 2026-12-22T14:00:00 2026-12-22T16:00:00            7200
#> 26 2026-12-22T16:00:00 2026-12-22T17:00:00            3600
#> 27 2026-12-22T17:00:00 2026-12-22T19:00:00            7200
#> 28 2026-12-22T19:00:00 2026-12-22T22:00:00           10800
#> 29 2026-12-22T22:00:00 2026-12-22T23:00:00            3600
#> 30 2026-12-22T23:00:00 2026-12-22T23:30:00            1800
#> 31 2026-12-22T23:30:00 2026-12-23T00:00:00            1800
#>                              title
#> 1   On The Fly With Bonus Coverage
#> 2                       On The Fly
#> 3                       On The Fly
#> 4                       On The Fly
#> 5                       On The Fly
#> 6                       On The Fly
#> 7                       On The Fly
#> 8                       On The Fly
#> 9                       On The Fly
#> 10                      On The Fly
#> 11                      On The Fly
#> 12                      On The Fly
#> 13                      On The Fly
#> 14                      On The Fly
#> 15                      On The Fly
#> 16                      On The Fly
#> 17                      On The Fly
#> 18                      On The Fly
#> 19                      On The Fly
#> 20                      On The Fly
#> 21                      On The Fly
#> 22                      On The Fly
#> 23                      On The Fly
#> 24                        NHL Game
#> 25                        NHL Game
#> 26        NHL Tonight: First Shift
#> 27                         NHL Now
#> 28                     NHL Tonight
#> 29 NHL Tonight With Bonus Coverage
#> 30                      On The Fly
#> 31                      On The Fly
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
#> 17                                                                                                                                                                                                                                On The Fly
#> 18                                                                                                                                                                                                                                On The Fly
#> 19                                                                                                                                                                                                                                On The Fly
#> 20                                                                                                                                                                                                                                On The Fly
#> 21                                                                                                                                                                                                                                On The Fly
#> 22                                                                                                                                                                                                                                On The Fly
#> 23                                                                                                                                                                                                                                On The Fly
#> 24                                                                                                                                                             Carolina Hurricanes at Vegas Golden Knights on 12/21/2026 From T-Mobile Arena
#> 25                                                                                                                                   NHL Monday Night Hockey: Washington Capitals at Toronto Maple Leafs on 12/21/2026 From Scotiabank Arena
#> 26                                                                                                                                                                                                                  NHL Tonight: First Shift
#> 27                                                                                                                                                                                                                                   NHL Now
#> 28                                                                                                                                                                                                                               NHL Tonight
#> 29                                                     Takes you on the ice with live look-ins, breaking news, real-time scores, and expert analysis. NHL Veterans breakdown highlights and demo game situations. (Live with bonus coverage)
#> 30                                                                                                                                                                                                                                On The Fly
#> 31                                                                                                                                                                                                                                On The Fly
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1   H60CARVGK12212026            HD            LIVE      onthefly.png
#> 2    HOTF27R122126SOR            HD            LIVE      onthefly.png
#> 3     HOTF27R122126CC            HD                      onthefly.png
#> 4     HOTF27R122126CC            HD                      onthefly.png
#> 5     HOTF27R122126CC            HD                      onthefly.png
#> 6     HOTF27R122126CC            HD                      onthefly.png
#> 7     HOTF27R122126CC            HD                      onthefly.png
#> 8     HOTF27R122126CC            HD                      onthefly.png
#> 9     HOTF27R122126CC            HD                      onthefly.png
#> 10    HOTF27R122126CC            HD                      onthefly.png
#> 11    HOTF27R122126CC            HD                      onthefly.png
#> 12    HOTF27R122126CC            HD                      onthefly.png
#> 13    HOTF27R122126CC            HD                      onthefly.png
#> 14    HOTF27R122126CC            HD                      onthefly.png
#> 15    HOTF27R122126CC            HD                      onthefly.png
#> 16    HOTF27R122126CC            HD                      onthefly.png
#> 17    HOTF27R122126CC            HD                      onthefly.png
#> 18    HOTF27R122126CC            HD                      onthefly.png
#> 19    HOTF27R122126CC            HD                      onthefly.png
#> 20    HOTF27R122126CC            HD                      onthefly.png
#> 21    HOTF27R122126CC            HD                      onthefly.png
#> 22    HOTF27R122126CC            HD                      onthefly.png
#> 23    HOTF27R122126CC            HD                      onthefly.png
#> 24 H120CARVGK12212026            HD                           nhl.png
#> 25 H120WSHTOR12212026            HD                           nhl.png
#> 26  HNHLTFS27122226LV            HD            LIVE                  
#> 27    HNOW27R122226LV            HD            LIVE        nhlnow.png
#> 28  HNHLT27RS122226LV            HD            LIVE    nhltonight.png
#> 29  H60CGYDAL12222026            HD            LIVE    nhltonight.png
#> 30   HOTF27R122226LVA            HD            LIVE      onthefly.png
#> 31   HOTF27R122226ACC            HD                      onthefly.png
#> 
# }
```
