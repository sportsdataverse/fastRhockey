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
#> [1] "2026-12-25"
#> 
#> $startDate
#> [1] "2026-12-11"
#> 
#> $endDate
#> [1] "2027-01-08"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-25T00:30:00 2026-12-25T01:00:00            1800
#> 2  2026-12-25T01:00:00 2026-12-25T02:00:00            3600
#> 3  2026-12-25T02:00:00 2026-12-25T04:00:00            7200
#> 4  2026-12-25T04:00:00 2026-12-25T06:00:00            7200
#> 5  2026-12-25T06:00:00 2026-12-25T08:00:00            7200
#> 6  2026-12-25T08:00:00 2026-12-25T10:00:00            7200
#> 7  2026-12-25T10:00:00 2026-12-25T12:00:00            7200
#> 8  2026-12-25T12:00:00 2026-12-25T13:00:00            3600
#> 9  2026-12-25T13:00:00 2026-12-25T13:30:00            1800
#> 10 2026-12-25T13:30:00 2026-12-25T14:00:00            1800
#> 11 2026-12-25T14:00:00 2026-12-25T16:00:00            7200
#> 12 2026-12-25T16:00:00 2026-12-25T18:00:00            7200
#> 13 2026-12-25T18:00:00 2026-12-25T19:00:00            3600
#> 14 2026-12-25T19:00:00 2026-12-25T20:00:00            3600
#> 15 2026-12-25T20:00:00 2026-12-25T21:00:00            3600
#> 16 2026-12-25T21:00:00 2026-12-25T22:00:00            3600
#> 17 2026-12-25T22:00:00 2026-12-25T23:00:00            3600
#> 18 2026-12-25T23:00:00 2026-12-26T00:00:00            3600
#>                                                                       title
#> 1                                     Breaking Down Barriers: S4 - 3 Nolans
#> 2  NHL Network Originals: The First NHL Winter Classic, Hockey Goes Outside
#> 3                                                                  NHL Game
#> 4                                                                  NHL Game
#> 5                                                                  NHL Game
#> 6                                                                  NHL Game
#> 7                                                                  NHL Game
#> 8                         Never Offside with Julie & Cat - Ep 1 - PK Subban
#> 9         NHL Network Countdown: World Junior Championship All-Time Moments
#> 10                 Breaking Down Barriers: S3 - The Future Of Girls' Hockey
#> 11                                          IIHF Women's World Championship
#> 12                                           IIHF World Junior Championship
#> 13                      NHL Tonight: 2027 World Junior Championship Preview
#> 14                      NHL Tonight: 2027 World Junior Championship Preview
#> 15                      NHL Tonight: 2027 World Junior Championship Preview
#> 16                      NHL Tonight: 2027 World Junior Championship Preview
#> 17                      NHL Tonight: 2027 World Junior Championship Preview
#> 18                       TSN Hockey: 2027 World Junior Championship Preview
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   description
#> 1                               Breaking Down Barriers returns for Season 4 on September 30, the National Day for Truth and Reconciliation, with the powerful story of Ted Nolan and his sons, Brandon and Jordan. Together, they run the 3NOLANS First Nation Hockey School, travelling to Indigenous communities across Canada to bring hockey, mentorship and opportunity to young players. This episode follows the Nolan family as they use the game they love to give back, strengthen communities and inspire the next generation of Indigenous youth.
#> 2                                                                                                                                                                  Marking the anniversary of the first-ever outdoor regular season NHL game, featuring the Pittsburgh Penguins and Buffalo Sabres.  The program takes a look back at Sidney Crosby's break-out performance as the Penguins' captain, the remarkable snow globe-like atmosphere during the game, and the overwhelmingly positive response to whether an outdoor NHL game could be pulled off.
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                            2008 Winter Classic Pittsbrugh Penguins at Buffalo Sabres from Ralph Wilson Stadium on 1/01/2008
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                     St. Louis Blues at Tampa Bay Lightning on 12/22/2026 From Benchmark International Arena
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                              New Jersey Devils at New York Rangers on 12/22/2026 From Madison Square Garden
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       Vegas Golden Knights at Anaheim Ducks on 12/22/2026 From Honda Center
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                             Montreal Canadiens at Columbus Blue Jackets on 12/22/2026 From Nationwide Arena
#> 8  Julie and Cat are back for Season 3 and are joined by former NHLer and current ESPN analyst PK Subban, who talks about the start of the 2026 season, fashion and some of his favorite players: Jack Hughes, David Pastrnak and Will Smith. He also shares with Julie & Cat some incredible stories about his former teammate, Carey Price, and offers up some great nuggets during "Hockey Superlatives". The girls start the episode with a little recap of their summer and they close it out with a BIG REVEAL for this upcoming season of the podcast.
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           NHL Network Countdown: World Junior Championship All-Time Moments
#> 10                                                                                                                                                                                                                                                                                                                                                                                                 Exploring the challenges girls and women face in hockey, including ice time and retention issues, while highlighting Gillian Apps' leadership in the sport
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   2026 IIHF Women's World Championship: Gold - USA vs Canada on 11/16/2026
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           2025 World Junior Gold Game: Finland at USA on 1/5/2025 From CTC
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        NHL Tonight: 2027 World Junior Championship Preview
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        NHL Tonight: 2027 World Junior Championship Preview
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        NHL Tonight: 2027 World Junior Championship Preview
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        NHL Tonight: 2027 World Junior Championship Preview
#> 17                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        NHL Tonight: 2027 World Junior Championship Preview
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         TSN Hockey: 2027 World Junior Championship Preview
#>              houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1          HTSNBDBS4EP01            HD                    nhlnetwork.png
#> 2      HNHLNORIG18WCAT10            HD                    nhlnetwork.png
#> 3            NHL_H0600CC            HD                           nhl.png
#> 4     H120STLTBL12222026            HD                           nhl.png
#> 5     H120NJDNYR12222026            HD                           nhl.png
#> 6     H120VGKANA12222026            HD                           nhl.png
#> 7     H120MTLCBJ12222026            HD                           nhl.png
#> 8     HNHLNEVOFFSIDES3E1            HD                    nhlnetwork.png
#> 9         HNHLNCTDWN1805            HD                 nhlncountdown.png
#> 10         HTSNBDBS3EP08            HD                    nhlnetwork.png
#> 11    H120WW26GOLD111626            HD                    nhlnetwork.png
#> 12 H120WJCGOLD01052025CC            HD                    nhlnetwork.png
#> 13     HNHLT27WJCPVIEWPT            HD            LIVE    nhltonight.png
#> 14     HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 15     HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 16     HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 17     HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 18       HTSNWJCPRVW27PT            HD                    nhlnetwork.png
#> 
# }
```
