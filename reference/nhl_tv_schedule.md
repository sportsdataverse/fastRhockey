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
#> [1] "2026-12-04"
#> 
#> $startDate
#> [1] "2026-11-20"
#> 
#> $endDate
#> [1] "2026-12-17"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-04T00:00:00 2026-12-04T01:00:00            3600
#> 2  2026-12-04T01:00:00 2026-12-04T02:00:00            3600
#> 3  2026-12-04T02:00:00 2026-12-04T03:00:00            3600
#> 4  2026-12-04T03:00:00 2026-12-04T04:00:00            3600
#> 5  2026-12-04T04:00:00 2026-12-04T05:00:00            3600
#> 6  2026-12-04T05:00:00 2026-12-04T06:00:00            3600
#> 7  2026-12-04T06:00:00 2026-12-04T07:00:00            3600
#> 8  2026-12-04T07:00:00 2026-12-04T08:00:00            3600
#> 9  2026-12-04T08:00:00 2026-12-04T09:00:00            3600
#> 10 2026-12-04T09:00:00 2026-12-04T10:00:00            3600
#> 11 2026-12-04T10:00:00 2026-12-04T11:00:00            3600
#> 12 2026-12-04T11:00:00 2026-12-04T13:00:00            7200
#> 13 2026-12-04T13:00:00 2026-12-04T15:00:00            7200
#> 14 2026-12-04T15:00:00 2026-12-04T16:00:00            3600
#> 15 2026-12-04T16:00:00 2026-12-04T17:00:00            3600
#> 16 2026-12-04T17:00:00 2026-12-04T19:00:00            7200
#> 17 2026-12-04T19:00:00 2026-12-04T20:00:00            3600
#> 18 2026-12-04T20:00:00 2026-12-04T23:00:00           10800
#> 19 2026-12-04T23:00:00 2026-12-05T00:00:00            3600
#>                                                      title
#> 1                           On The Fly With Bonus Coverage
#> 2                                               On The Fly
#> 3                                               On The Fly
#> 4                                               On The Fly
#> 5                                               On The Fly
#> 6                                               On The Fly
#> 7                                               On The Fly
#> 8                                               On The Fly
#> 9                                               On The Fly
#> 10                                              On The Fly
#> 11                                              On The Fly
#> 12                                                NHL Game
#> 13                                                NHL Game
#> 14 Never Offside with Julie & Cat - Ep 10 - Boomer Esiason
#> 15                                NHL Tonight: First Shift
#> 16                                                 NHL Now
#> 17                                             NHL Tonight
#> 18                    Regular Season Hockey on NHL Network
#> 19                          On The Fly With Bonus Coverage
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            description
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                            Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           On The Fly
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      Colorado Avalanche at Detroit Red Wings on 12/3/2026 From Little Caesars Arena
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               Washington Capitals at Edmonton Oilers on 12/3/2026 From Rogers Place
#> 14 Cat and Sydney are at NHL HQ in NYC and joined by Syd's father, former NFL MVP Boomer Esiason. Boomer shares stories from his standout playing and broadcasting career and his lifelong New York Rangers fandom. The conversation covers the origin of his jersey freezing superstition, his first meetings with Matt Martin and Matthew Schaefer, his role in facilitating his son-in-law's trade back to the Islanders, how Syd made Boomer turn down a Dancing With the Stars invite, and that time he installed an air conditioning unit with former Islanders owner Charles Wang. To wrap the show, the Never Offside crew presents Boomer with a few gifts. from the freezer!
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            NHL Tonight: First Shift
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             NHL Now
#> 17                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         NHL Tonight
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           Chicago Blackhawks at St. Louis Blues on 12/4/2026 From Enterprise Center
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                           Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#>            houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    H60UTAVGK12032026            HD            LIVE      onthefly.png
#> 2     HOTF27R120326SOR            HD            LIVE      onthefly.png
#> 3      HOTF27R120326CC            HD                      onthefly.png
#> 4      HOTF27R120326CC            HD                      onthefly.png
#> 5      HOTF27R120326CC            HD                      onthefly.png
#> 6      HOTF27R120326CC            HD                      onthefly.png
#> 7      HOTF27R120326CC            HD                      onthefly.png
#> 8      HOTF27R120326CC            HD                      onthefly.png
#> 9      HOTF27R120326CC            HD                      onthefly.png
#> 10     HOTF27R120326CC            HD                      onthefly.png
#> 11     HOTF27R120326CC            HD                      onthefly.png
#> 12  H120COLDET12032026            HD                           nhl.png
#> 13  H120WSHEDM12032026            HD                           nhl.png
#> 14 HNHLNEVOFFSIDES3E10            HD                    nhlnetwork.png
#> 15   HNHLTFS27120426LV            HD            LIVE                  
#> 16     HNOW27R120426LV            HD            LIVE        nhlnow.png
#> 17   HNHLT27RS120426LV            HD            LIVE    nhltonight.png
#> 18  H180CHISTL12042026            HD            LIVE           nhl.png
#> 19   H60BUFVAN12042026            HD            LIVE      onthefly.png
#> 
# }
```
