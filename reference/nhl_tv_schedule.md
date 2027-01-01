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
#> [1] "2027-01-01"
#> 
#> $startDate
#> [1] "2026-12-18"
#> 
#> $endDate
#> [1] "2027-01-14"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2027-01-01T00:00:00 2027-01-01T01:00:00            3600
#> 2  2027-01-01T01:00:00 2027-01-01T02:00:00            3600
#> 3  2027-01-01T02:00:00 2027-01-01T03:00:00            3600
#> 4  2027-01-01T03:00:00 2027-01-01T04:00:00            3600
#> 5  2027-01-01T04:00:00 2027-01-01T05:00:00            3600
#> 6  2027-01-01T05:00:00 2027-01-01T06:00:00            3600
#> 7  2027-01-01T06:00:00 2027-01-01T07:00:00            3600
#> 8  2027-01-01T07:00:00 2027-01-01T08:00:00            3600
#> 9  2027-01-01T08:00:00 2027-01-01T09:00:00            3600
#> 10 2027-01-01T09:00:00 2027-01-01T10:00:00            3600
#> 11 2027-01-01T10:00:00 2027-01-01T11:00:00            3600
#> 12 2027-01-01T11:00:00 2027-01-01T12:00:00            3600
#> 13 2027-01-01T12:00:00 2027-01-01T13:00:00            3600
#> 14 2027-01-01T13:00:00 2027-01-01T14:30:00            5400
#> 15 2027-01-01T14:30:00 2027-01-01T15:00:00            1800
#> 16 2027-01-01T15:00:00 2027-01-01T17:00:00            7200
#> 17 2027-01-01T17:00:00 2027-01-01T18:00:00            3600
#> 18 2027-01-01T18:00:00 2027-01-01T21:00:00           10800
#> 19 2027-01-01T21:00:00 2027-01-01T21:30:00            1800
#> 20 2027-01-01T21:30:00 2027-01-01T22:00:00            1800
#> 21 2027-01-01T22:00:00 2027-01-01T22:30:00            1800
#> 22 2027-01-01T22:30:00 2027-01-01T23:00:00            1800
#> 23 2027-01-01T23:00:00 2027-01-02T01:00:00            7200
#>                                                           title
#> 1                                                    On The Fly
#> 2                                                    On The Fly
#> 3                                                    On The Fly
#> 4                                                    On The Fly
#> 5                                                    On The Fly
#> 6                                                    On The Fly
#> 7                                                    On The Fly
#> 8                                                    On The Fly
#> 9                                                    On The Fly
#> 10                                                   On The Fly
#> 11                                                   On The Fly
#> 12                                                   On The Fly
#> 13                                                   On The Fly
#> 14 Fight For Life with Tony Granato: Ep 5 - The Journey Forward
#> 15                                   USHL: Players First - Ep 4
#> 16                                                     NHL Game
#> 17      Never Offside with Julie & Cat - Ep 6 - Scott Wedgewood
#> 18                         Regular Season Hockey on NHL Network
#> 19                                                   On The Fly
#> 20                                                   On The Fly
#> 21                                                   On The Fly
#> 22                                                   On The Fly
#> 23                                                     NHL Game
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                description
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               On The Fly
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 14                                            Denna, Matt, AJ, and Jake each experienced life-altering spinal cord injuries that changed far more than their hockey careers. In an instant, the futures they had imagined looked completely different, and each was faced with the challenge of rebuilding a life on new terms. In this episode of Fight for Life, they share the realities of that journey, the unique gym that brought them together, and the friendships that have helped them navigate the challenges, find community, and discover a new way forward.
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              USHL: Players First - Ep 4
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                          2027 Winter Classic: Colorado Avalanche at Utah Mammoth on 12/31/2026 From Rice-Eccles Stadium
#> 17 Cat and Julie are joined by Colorado Avalanche goaltender Scott Wedgewood and his wife, Brittany, to discuss life as an NHL goalie, superstitions of a goalie's wife, and their fast-growing book club Wedge's Book Wall, a favorite among Avs fans. The conversation covers the origin of their love story, how the couple bonded over reading, Scott's favorite times to squeeze in a few game-day chapters, the founding of their book club, and upcoming Book Nights at Ball Arena, while Cat and Julie enjoy a few late-night sips of their new favorite beverage.
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 Minnesota Wild at Pittsburgh Penguins on 1/1/2027 From PPG Paints Arena
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 21                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              On The Fly
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 Minnesota Wild at Pittsburgh Penguins on 1/1/2027 From PPG Paints Arena
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    HOTF27R123126SOR            HD            LIVE      onthefly.png
#> 2     HOTF27R123126CC            HD                      onthefly.png
#> 3     HOTF27R123126CC            HD                      onthefly.png
#> 4     HOTF27R123126CC            HD                      onthefly.png
#> 5     HOTF27R123126CC            HD                      onthefly.png
#> 6     HOTF27R123126CC            HD                      onthefly.png
#> 7     HOTF27R123126CC            HD                      onthefly.png
#> 8     HOTF27R123126CC            HD                      onthefly.png
#> 9     HOTF27R123126CC            HD                      onthefly.png
#> 10    HOTF27R123126CC            HD                      onthefly.png
#> 11    HOTF27R123126CC            HD                      onthefly.png
#> 12    HOTF27R123126CC            HD                      onthefly.png
#> 13    HOTF27R123126CC            HD                      onthefly.png
#> 14        HNHLFFLEP05            HD                    nhlnetwork.png
#> 15       HNHLUSHLEP04            HD                    nhlnetwork.png
#> 16 H120COLUTA12312026            HD                           nhl.png
#> 17 HNHLNEVOFFSIDES3E6            HD                    nhlnetwork.png
#> 18 H180MINPIT01012027            HD            LIVE           nhl.png
#> 19   HOTF27R010127SOR            HD            LIVE      onthefly.png
#> 20    HOTF27R010127CC            HD                      onthefly.png
#> 21    HOTF27R010127CC            HD                      onthefly.png
#> 22    HOTF27R010127CC            HD                      onthefly.png
#> 23 H120MINPIT01012027            HD                           nhl.png
#> 
# }
```
