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
#> [1] "2026-12-24"
#> 
#> $startDate
#> [1] "2026-12-10"
#> 
#> $endDate
#> [1] "2027-01-07"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-24T00:00:00 2026-12-24T01:00:00            3600
#> 2  2026-12-24T01:00:00 2026-12-24T02:00:00            3600
#> 3  2026-12-24T02:00:00 2026-12-24T04:00:00            7200
#> 4  2026-12-24T04:00:00 2026-12-24T05:00:00            3600
#> 5  2026-12-24T05:00:00 2026-12-24T06:00:00            3600
#> 6  2026-12-24T06:00:00 2026-12-24T07:00:00            3600
#> 7  2026-12-24T07:00:00 2026-12-24T08:00:00            3600
#> 8  2026-12-24T08:00:00 2026-12-24T09:00:00            3600
#> 9  2026-12-24T09:00:00 2026-12-24T10:00:00            3600
#> 10 2026-12-24T10:00:00 2026-12-24T11:00:00            3600
#> 11 2026-12-24T11:00:00 2026-12-24T12:00:00            3600
#> 12 2026-12-24T12:00:00 2026-12-24T14:00:00            7200
#> 13 2026-12-24T14:00:00 2026-12-24T16:00:00            7200
#> 14 2026-12-24T16:00:00 2026-12-24T18:00:00            7200
#> 15 2026-12-24T18:00:00 2026-12-24T20:00:00            7200
#> 16 2026-12-24T20:00:00 2026-12-24T21:30:00            5400
#> 17 2026-12-24T21:30:00 2026-12-24T22:00:00            1800
#> 18 2026-12-24T22:00:00 2026-12-24T22:30:00            1800
#> 19 2026-12-24T22:30:00 2026-12-24T23:00:00            1800
#> 20 2026-12-24T23:00:00 2026-12-25T00:30:00            5400
#>                                                           title
#> 1                                                   NHL Tonight
#> 2                                                   NHL Tonight
#> 3                                                      NHL Game
#> 4                                                   NHL Tonight
#> 5                                                   NHL Tonight
#> 6                                                   NHL Tonight
#> 7                                                   NHL Tonight
#> 8                                                   NHL Tonight
#> 9                                                   NHL Tonight
#> 10                                                  NHL Tonight
#> 11                                                  NHL Tonight
#> 12                                                     NHL Game
#> 13                                                     NHL Game
#> 14                  Road To Victory: The New York Rangers Story
#> 15                                                     NHL Game
#> 16 Fight For Life with Tony Granato: Ep 5 - The Journey Forward
#> 17                        Breaking Down Barriers: S4 - 3 Nolans
#> 18                     Breaking Down Barriers: S3 - Para Dreams
#> 19        Breaking Down Barriers: S3 - Best Of The Season PT. 1
#> 20 Fight For Life with Tony Granato: Ep 5 - The Journey Forward
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      description
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          Vegas Golden Knights at Anaheim Ducks on 12/22/2026 From Honda Center
#> 4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 5                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 9                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    NHL Tonight
#> 10                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   NHL Tonight
#> 11                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   NHL Tonight
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               Montreal Canadiens at Columbus Blue Jackets on 12/22/2026 From Nationwide Arena
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         Vegas Golden Knights at Anaheim Ducks on 12/22/2026 From Honda Center
#> 14 ROAD TO VICTORY is a celebration of the most impactful and greatest days of the 1994 season. These are the stories from the passionate and devoted fans who lived through the every heartbreaking defeat and epic ending. For Rangers fans, ROAD TO VICTORY is your story. ROAD TO VICTORY is a gathering of the never before heard passionate, emotional and unforgettable stories of Rangers fans and also the Blueshirt legends like Mark Messier, Brian Leetch, Mike Richter, Mike Keenan, Adam Graves and many others that helped make these moments happen.This is the untold story behind the Rangers days of pain, days of pain, days of heroics and ROAD TO VICTORY.
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                New Jersey Devils at New York Rangers on 12/22/2026 From Madison Square Garden
#> 16                                                                                                                                                  Denna, Matt, AJ, and Jake each experienced life-altering spinal cord injuries that changed far more than their hockey careers. In an instant, the futures they had imagined looked completely different, and each was faced with the challenge of rebuilding a life on new terms. In this episode of Fight for Life, they share the realities of that journey, the unique gym that brought them together, and the friendships that have helped them navigate the challenges, find community, and discover a new way forward.
#> 17                                                                                                                                                 Breaking Down Barriers returns for Season 4 on September 30, the National Day for Truth and Reconciliation, with the powerful story of Ted Nolan and his sons, Brandon and Jordan. Together, they run the 3NOLANS First Nation Hockey School, travelling to Indigenous communities across Canada to bring hockey, mentorship and opportunity to young players. This episode follows the Nolan family as they use the game they love to give back, strengthen communities and inspire the next generation of Indigenous youth.
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   The story of a groundbreaking initiative, led by Karina Villegas and four Paralympians, to introduce Para hockey to Mexico.
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    A countdown of the top hockey moments in BREAKING DOWN BARRIERS Season 03.
#> 20                                                                                                                                                  Denna, Matt, AJ, and Jake each experienced life-altering spinal cord injuries that changed far more than their hockey careers. In an instant, the futures they had imagined looked completely different, and each was faced with the challenge of rebuilding a life on new terms. In this episode of Fight for Life, they share the realities of that journey, the unique gym that brought them together, and the friendships that have helped them navigate the challenges, find community, and discover a new way forward.
#>           houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1   HNHLT27RS122326CC            HD                    nhltonight.png
#> 2   HNHLT27RS122326CC            HD                    nhltonight.png
#> 3  H120VGKANA12222026            HD                           nhl.png
#> 4   HNHLT27RS122326CC            HD                    nhltonight.png
#> 5   HNHLT27RS122326CC            HD                    nhltonight.png
#> 6   HNHLT27RS122326CC            HD                    nhltonight.png
#> 7   HNHLT27RS122326CC            HD                    nhltonight.png
#> 8   HNHLT27RS122326CC            HD                    nhltonight.png
#> 9   HNHLT27RS122326CC            HD                    nhltonight.png
#> 10  HNHLT27RS122326CC            HD                    nhltonight.png
#> 11  HNHLT27RS122326CC            HD                    nhltonight.png
#> 12 H120MTLCBJ12222026            HD                           nhl.png
#> 13 H120VGKANA12222026            HD                           nhl.png
#> 14              H1100            HD                    nhlnetwork.png
#> 15 H120NJDNYR12222026            HD                           nhl.png
#> 16        HNHLFFLEP05            HD                    nhlnetwork.png
#> 17      HTSNBDBS4EP01            HD                    nhlnetwork.png
#> 18      HTSNBDBS3EP05            HD                    nhlnetwork.png
#> 19      HTSNBDBS3EP09            HD                    nhlnetwork.png
#> 20        HNHLFFLEP05            HD                    nhlnetwork.png
#> 
# }
```
