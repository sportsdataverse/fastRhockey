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
#> [1] "2026-12-30"
#> 
#> $startDate
#> [1] "2026-12-16"
#> 
#> $endDate
#> [1] "2027-01-12"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-30T00:00:00 2026-12-30T01:00:00            3600
#> 2  2026-12-30T01:00:00 2026-12-30T02:00:00            3600
#> 3  2026-12-30T02:00:00 2026-12-30T03:00:00            3600
#> 4  2026-12-30T03:00:00 2026-12-30T04:00:00            3600
#> 5  2026-12-30T04:00:00 2026-12-30T05:00:00            3600
#> 6  2026-12-30T05:00:00 2026-12-30T06:00:00            3600
#> 7  2026-12-30T06:00:00 2026-12-30T07:00:00            3600
#> 8  2026-12-30T07:00:00 2026-12-30T08:00:00            3600
#> 9  2026-12-30T08:00:00 2026-12-30T09:00:00            3600
#> 10 2026-12-30T09:00:00 2026-12-30T10:00:00            3600
#> 11 2026-12-30T10:00:00 2026-12-30T12:00:00            7200
#> 12 2026-12-30T12:00:00 2026-12-30T14:00:00            7200
#> 13 2026-12-30T14:00:00 2026-12-30T16:30:00            9000
#> 14 2026-12-30T16:30:00 2026-12-30T17:30:00            3600
#> 15 2026-12-30T17:30:00 2026-12-30T20:00:00            9000
#> 16 2026-12-30T20:00:00 2026-12-30T21:00:00            3600
#> 17 2026-12-30T21:00:00 2026-12-30T22:00:00            3600
#> 18 2026-12-30T22:00:00 2026-12-30T22:30:00            1800
#> 19 2026-12-30T22:30:00 2026-12-30T23:00:00            1800
#> 20 2026-12-30T23:00:00 2026-12-30T23:30:00            1800
#> 21 2026-12-30T23:30:00 2026-12-31T00:00:00            1800
#>                                                     title
#> 1                          On The Fly With Bonus Coverage
#> 2                                              On The Fly
#> 3                                              On The Fly
#> 4                                              On The Fly
#> 5                                              On The Fly
#> 6                                              On The Fly
#> 7                                              On The Fly
#> 8                                              On The Fly
#> 9                                              On The Fly
#> 10                                             On The Fly
#> 11                                               NHL Game
#> 12                                               NHL Game
#> 13                    IIHF World Junior Championship Game
#> 14 Never Offside with Julie & Cat - Ep 11 - Laila Edwards
#> 15                    IIHF World Junior Championship Game
#> 16                                            NHL Tonight
#> 17                        NHL Tonight With Bonus Coverage
#> 18                                             On The Fly
#> 19                                             On The Fly
#> 20                                             On The Fly
#> 21                                             On The Fly
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      description
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     On The Fly
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    On The Fly
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Carolina Hurricanes at Pittsburgh Penguins on 12/29/2026 From PPG Paints Arena
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                Detroit Red Wings at New York Rangers on 12/29/2026 From Madison Square Garden
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              Latvia at Norway on 12/30/2026 From Rogers Place
#> 14 Julie and Cat are joined by Olympic gold medalist and PWHL star Laila Edwards. Laila talks about the overwhelmingly positive reaction in San Jose for the Sea Lions, her Olympic experience in Milan and explains why she's not entirely sure where her Olympic gold medal is. She takes the girls through her interactions with the Kelce Brothers, Megan Thee Stallion and WillMack.... does she really live in WillMack's basement??? Plus, she shares a great Jalen Brunson story and explains why she needed to get a "Bat Phone" after winning Gold in Milan. The girls start off the episode recapping Ty's 1000th game in NYC and wrap up with a hilarious story on how they ended up on the glass at MSG as Ty took the ice for his milestone game.�
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            Slovakia at Germany on 12/30/2026 From WP Centrium
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   NHL Tonight
#> 17                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         Takes you on the ice with live look-ins, breaking news, real-time scores, and expert analysis. NHL Veterans breakdown highlights and demo game situations. (Live with bonus coverage)
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    On The Fly
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    On The Fly
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    On The Fly
#> 21                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    On The Fly
#>            houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    H60TORANA12292026            HD            LIVE      onthefly.png
#> 2     HOTF27R122926SOR            HD            LIVE      onthefly.png
#> 3      HOTF27R122926CC            HD                      onthefly.png
#> 4      HOTF27R122926CC            HD                      onthefly.png
#> 5      HOTF27R122926CC            HD                      onthefly.png
#> 6      HOTF27R122926CC            HD                      onthefly.png
#> 7      HOTF27R122926CC            HD                      onthefly.png
#> 8      HOTF27R122926CC            HD                      onthefly.png
#> 9      HOTF27R122926CC            HD                      onthefly.png
#> 10     HOTF27R122926CC            HD                      onthefly.png
#> 11  H120CARPIT12292026            HD                           nhl.png
#> 12  H120DETNYR12292026            HD                           nhl.png
#> 13  H150LATNOR12302026            HD            LIVE    nhlnetwork.png
#> 14 HNHLNEVOFFSIDES3E11            HD                    nhlnetwork.png
#> 15  H150SVKGER12302026            HD            LIVE    nhlnetwork.png
#> 16  HNHLT27RS123026LVB            HD            LIVE    nhltonight.png
#> 17   H60BUFFLA12302026            HD            LIVE    nhltonight.png
#> 18    HOTF27R123026LVA            HD            LIVE      onthefly.png
#> 19    HOTF27R123026ACC            HD                      onthefly.png
#> 20    HOTF27R123026ACC            HD                      onthefly.png
#> 21    HOTF27R123026ACC            HD                      onthefly.png
#> 
# }
```
