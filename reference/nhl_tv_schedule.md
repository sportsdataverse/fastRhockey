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
#> [1] "2026-12-26"
#> 
#> $startDate
#> [1] "2026-12-12"
#> 
#> $endDate
#> [1] "2027-01-08"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-26T00:00:00 2026-12-26T01:00:00            3600
#> 2  2026-12-26T01:00:00 2026-12-26T02:00:00            3600
#> 3  2026-12-26T02:00:00 2026-12-26T03:00:00            3600
#> 4  2026-12-26T03:00:00 2026-12-26T04:00:00            3600
#> 5  2026-12-26T04:00:00 2026-12-26T05:00:00            3600
#> 6  2026-12-26T05:00:00 2026-12-26T06:00:00            3600
#> 7  2026-12-26T06:00:00 2026-12-26T07:00:00            3600
#> 8  2026-12-26T07:00:00 2026-12-26T08:00:00            3600
#> 9  2026-12-26T08:00:00 2026-12-26T09:00:00            3600
#> 10 2026-12-26T09:00:00 2026-12-26T10:00:00            3600
#> 11 2026-12-26T10:00:00 2026-12-26T11:00:00            3600
#> 12 2026-12-26T11:00:00 2026-12-26T12:00:00            3600
#> 13 2026-12-26T12:00:00 2026-12-26T12:30:00            1800
#> 14 2026-12-26T12:30:00 2026-12-26T13:00:00            1800
#> 15 2026-12-26T13:00:00 2026-12-26T15:30:00            9000
#> 16 2026-12-26T15:30:00 2026-12-26T18:00:00            9000
#> 17 2026-12-26T18:00:00 2026-12-26T20:30:00            9000
#> 18 2026-12-26T20:30:00 2026-12-26T23:00:00            9000
#> 19 2026-12-26T23:00:00 2026-12-27T00:00:00            3600
#>                                                      title
#> 1      NHL Tonight: 2027 World Junior Championship Preview
#> 2       TSN Hockey: 2027 World Junior Championship Preview
#> 3      NHL Tonight: 2027 World Junior Championship Preview
#> 4       TSN Hockey: 2027 World Junior Championship Preview
#> 5      NHL Tonight: 2027 World Junior Championship Preview
#> 6       TSN Hockey: 2027 World Junior Championship Preview
#> 7      NHL Tonight: 2027 World Junior Championship Preview
#> 8       TSN Hockey: 2027 World Junior Championship Preview
#> 9      NHL Tonight: 2027 World Junior Championship Preview
#> 10      TSN Hockey: 2027 World Junior Championship Preview
#> 11     NHL Tonight: 2027 World Junior Championship Preview
#> 12     NHL Tonight: 2027 World Junior Championship Preview
#> 13                              USHL: Players First - Ep 4
#> 14 Breaking Down Barriers: S4 - Anthony Duclair Foundation
#> 15                     IIHF World Junior Championship Game
#> 16                     IIHF World Junior Championship Game
#> 17                     IIHF World Junior Championship Game
#> 18                          IIHF World Junior Championship
#> 19                                              On The Fly
#>                                                                                                                                                                                                                                                                                                                             description
#> 1                                                                                                                                                                                                                                                                                   NHL Tonight: 2027 World Junior Championship Preview
#> 2                                                                                                                                                                                                                                                                                    TSN Hockey: 2027 World Junior Championship Preview
#> 3                                                                                                                                                                                                                                                                                   NHL Tonight: 2027 World Junior Championship Preview
#> 4                                                                                                                                                                                                                                                                                    TSN Hockey: 2027 World Junior Championship Preview
#> 5                                                                                                                                                                                                                                                                                   NHL Tonight: 2027 World Junior Championship Preview
#> 6                                                                                                                                                                                                                                                                                    TSN Hockey: 2027 World Junior Championship Preview
#> 7                                                                                                                                                                                                                                                                                   NHL Tonight: 2027 World Junior Championship Preview
#> 8                                                                                                                                                                                                                                                                                    TSN Hockey: 2027 World Junior Championship Preview
#> 9                                                                                                                                                                                                                                                                                   NHL Tonight: 2027 World Junior Championship Preview
#> 10                                                                                                                                                                                                                                                                                   TSN Hockey: 2027 World Junior Championship Preview
#> 11                                                                                                                                                                                                                                                                                  NHL Tonight: 2027 World Junior Championship Preview
#> 12                                                                                                                                                                                                                                                                                  NHL Tonight: 2027 World Junior Championship Preview
#> 13                                                                                                                                                                                                                                                                                                           USHL: Players First - Ep 4
#> 14 The Anthony Duclair Foundation is making a lasting impact by funding a synthetic ice rink in Florida, creating year-round training opportunities for young athletes. Through this initiative, the foundation is expanding access to the game-especially in underserved communities-and inspiring a more inclusive future for hockey.
#> 15                                                                                                                                                                                                                                                                                    Norway at Czechia on 12/26/2026 From Rogers Place
#> 16                                                                                                                                                                                                                                                                                     Finland at Sweden on 12/26/2026 From WP Centrium
#> 17                                                                                                                                                                                                                                                                                Switzerland at Canada on 12/26/2026 From Rogers Place
#> 18                                                                                                                                                                                                                                                                              Germany at United States on 12/26/2026 From WP Centrium
#> 19                                                                                                                                                                                                                                                                                                                           On The Fly
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1   HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 2     HTSNWJCPRVW27CC            HD                    nhlnetwork.png
#> 3   HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 4     HTSNWJCPRVW27CC            HD                    nhlnetwork.png
#> 5   HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 6     HTSNWJCPRVW27CC            HD                    nhlnetwork.png
#> 7   HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 8     HTSNWJCPRVW27CC            HD                    nhlnetwork.png
#> 9   HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 10    HTSNWJCPRVW27CC            HD                    nhlnetwork.png
#> 11  HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 12  HNHLT27WJCPVIEWCC            HD                    nhltonight.png
#> 13       HNHLUSHLEP04            HD                    nhlnetwork.png
#> 14      HTSNBDBS4EP02            HD                    nhlnetwork.png
#> 15 H150NORCZE12262026            HD            LIVE    nhlnetwork.png
#> 16 H150FINSWE12262026            HD            LIVE    nhlnetwork.png
#> 17 H150SUICAN12262026            HD            LIVE    nhlnetwork.png
#> 18 H150GERUSA12262026            HD            LIVE    nhlnetwork.png
#> 19   HOTF27R122626LVA            HD            LIVE      onthefly.png
#> 
# }
```
