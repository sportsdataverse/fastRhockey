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
#> [1] "2026-12-12"
#> 
#> $startDate
#> [1] "2026-11-28"
#> 
#> $endDate
#> [1] "2026-12-22"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-12T00:00:00 2026-12-12T01:00:00            3600
#> 2  2026-12-12T01:00:00 2026-12-12T01:30:00            1800
#> 3  2026-12-12T01:30:00 2026-12-12T02:00:00            1800
#> 4  2026-12-12T02:00:00 2026-12-12T02:30:00            1800
#> 5  2026-12-12T02:30:00 2026-12-12T03:00:00            1800
#> 6  2026-12-12T03:00:00 2026-12-12T03:30:00            1800
#> 7  2026-12-12T03:30:00 2026-12-12T04:00:00            1800
#> 8  2026-12-12T04:00:00 2026-12-12T04:30:00            1800
#> 9  2026-12-12T04:30:00 2026-12-12T05:00:00            1800
#> 10 2026-12-12T05:00:00 2026-12-12T05:30:00            1800
#> 11 2026-12-12T05:30:00 2026-12-12T06:00:00            1800
#> 12 2026-12-12T06:00:00 2026-12-12T06:30:00            1800
#> 13 2026-12-12T06:30:00 2026-12-12T07:00:00            1800
#> 14 2026-12-12T07:00:00 2026-12-12T07:30:00            1800
#> 15 2026-12-12T07:30:00 2026-12-12T08:00:00            1800
#> 16 2026-12-12T08:00:00 2026-12-12T08:30:00            1800
#> 17 2026-12-12T08:30:00 2026-12-12T09:00:00            1800
#> 18 2026-12-12T09:00:00 2026-12-12T09:30:00            1800
#> 19 2026-12-12T09:30:00 2026-12-12T10:00:00            1800
#> 20 2026-12-12T10:00:00 2026-12-12T10:30:00            1800
#> 21 2026-12-12T10:30:00 2026-12-12T11:00:00            1800
#> 22 2026-12-12T11:00:00 2026-12-12T11:30:00            1800
#> 23 2026-12-12T11:30:00 2026-12-12T12:00:00            1800
#> 24 2026-12-12T12:00:00 2026-12-12T12:30:00            1800
#> 25 2026-12-12T12:30:00 2026-12-12T13:00:00            1800
#> 26 2026-12-12T13:00:00 2026-12-12T16:00:00           10800
#> 27 2026-12-12T16:00:00 2026-12-12T16:30:00            1800
#> 28 2026-12-12T16:30:00 2026-12-12T17:00:00            1800
#> 29 2026-12-12T17:00:00 2026-12-12T18:00:00            3600
#> 30 2026-12-12T18:00:00 2026-12-12T18:30:00            1800
#> 31 2026-12-12T18:30:00 2026-12-12T19:00:00            1800
#> 32 2026-12-12T19:00:00 2026-12-12T22:00:00           10800
#> 33 2026-12-12T22:00:00 2026-12-12T23:00:00            3600
#> 34 2026-12-12T23:00:00 2026-12-13T00:00:00            3600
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
#> 11                                             On The Fly
#> 12                                             On The Fly
#> 13                                             On The Fly
#> 14                                             On The Fly
#> 15                                             On The Fly
#> 16                                             On The Fly
#> 17                                             On The Fly
#> 18                                             On The Fly
#> 19                                             On The Fly
#> 20                                             On The Fly
#> 21                                             On The Fly
#> 22                                             On The Fly
#> 23                             USHL: Players First - Ep 1
#> 24                             USHL: Players First - Ep 2
#> 25                                             On The Fly
#> 26                                   NHL Network Showcase
#> 27                             USHL: Players First - Ep 1
#> 28                             USHL: Players First - Ep 2
#> 29 Never Offside with Julie & Cat - Ep 11 - Laila Edwards
#> 30                                              Top Shelf
#> 31                            NHL Hockey Central Saturday
#> 32                   Regular Season Hockey on NHL Network
#> 33                         On The Fly With Bonus Coverage
#> 34                         On The Fly With Bonus Coverage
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
#> 23                                                                                                                                                                                                                USHL: Players First - Ep 1
#> 24                                                                                                                                                                                                                USHL: Players First - Ep 2
#> 25                                                                                                                                                                                                                                On The Fly
#> 26                                                                                                                                                                           New Jersey Devils at Boston Bruins on 12/12/2026 From TD Garden
#> 27                                                                                                                                                                                                                USHL: Players First - Ep 1
#> 28                                                                                                                                                                                                                USHL: Players First - Ep 2
#> 29                                                                                                                                                                                    Never Offside with Julie & Cat - Ep 11 - Laila Edwards
#> 30                                                                                                                                                                                                                                 Top Shelf
#> 31                                                                                                                                                                                                               NHL Hockey Central Saturday
#> 32                                                                                                                                                                Edmonton Oilers at Ottawa Senators on 12/12/2026 From Canadian Tire Centre
#> 33 Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#> 34 Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#>            houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    H60LAKSJS12112026            HD            LIVE      onthefly.png
#> 2     HOTF27R121126SOR            HD            LIVE      onthefly.png
#> 3      HOTF27R121126CC            HD                      onthefly.png
#> 4      HOTF27R121126CC            HD                      onthefly.png
#> 5      HOTF27R121126CC            HD                      onthefly.png
#> 6      HOTF27R121126CC            HD                      onthefly.png
#> 7      HOTF27R121126CC            HD                      onthefly.png
#> 8      HOTF27R121126CC            HD                      onthefly.png
#> 9      HOTF27R121126CC            HD                      onthefly.png
#> 10     HOTF27R121126CC            HD                      onthefly.png
#> 11     HOTF27R121126CC            HD                      onthefly.png
#> 12     HOTF27R121126CC            HD                      onthefly.png
#> 13     HOTF27R121126CC            HD                      onthefly.png
#> 14     HOTF27R121126CC            HD                      onthefly.png
#> 15     HOTF27R121126CC            HD                      onthefly.png
#> 16     HOTF27R121126CC            HD                      onthefly.png
#> 17     HOTF27R121126CC            HD                      onthefly.png
#> 18     HOTF27R121126CC            HD                      onthefly.png
#> 19     HOTF27R121126CC            HD                      onthefly.png
#> 20     HOTF27R121126CC            HD                      onthefly.png
#> 21     HOTF27R121126CC            HD                      onthefly.png
#> 22     HOTF27R121126CC            HD                      onthefly.png
#> 23        HNHLUSHLEP01            HD                    nhlnetwork.png
#> 24        HNHLUSHLEP02            HD                    nhlnetwork.png
#> 25     HOTF27R121126CC            HD                      onthefly.png
#> 26  H180NJDBOS12122026            HD            LIVE           nhl.png
#> 27        HNHLUSHLEP01            HD                    nhlnetwork.png
#> 28        HNHLUSHLEP02            HD                    nhlnetwork.png
#> 29 HNHLNEVOFFSIDES3E11            HD                    nhlnetwork.png
#> 30       HTS27121226PT            HD                      topshelf.png
#> 31      HHCS27121226LV            HD            LIVE hockeycentral.png
#> 32  H180EDMOTT12122026            HD            LIVE           nhl.png
#> 33   H60STLDAL12122026            HD            LIVE      onthefly.png
#> 34   H60WSHCOL12122026            HD            LIVE      onthefly.png
#> 
# }
```
