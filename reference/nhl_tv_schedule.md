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
#> [1] "2026-12-05"
#> 
#> $startDate
#> [1] "2026-11-21"
#> 
#> $endDate
#> [1] "2026-12-18"
#> 
#> $broadcasts
#>              startTime             endTime durationSeconds
#> 1  2026-12-05T00:00:00 2026-12-05T01:00:00            3600
#> 2  2026-12-05T01:00:00 2026-12-05T01:30:00            1800
#> 3  2026-12-05T01:30:00 2026-12-05T02:00:00            1800
#> 4  2026-12-05T02:00:00 2026-12-05T02:30:00            1800
#> 5  2026-12-05T02:30:00 2026-12-05T03:00:00            1800
#> 6  2026-12-05T03:00:00 2026-12-05T03:30:00            1800
#> 7  2026-12-05T03:30:00 2026-12-05T04:00:00            1800
#> 8  2026-12-05T04:00:00 2026-12-05T04:30:00            1800
#> 9  2026-12-05T04:30:00 2026-12-05T05:00:00            1800
#> 10 2026-12-05T05:00:00 2026-12-05T05:30:00            1800
#> 11 2026-12-05T05:30:00 2026-12-05T06:00:00            1800
#> 12 2026-12-05T06:00:00 2026-12-05T06:30:00            1800
#> 13 2026-12-05T06:30:00 2026-12-05T07:00:00            1800
#> 14 2026-12-05T07:00:00 2026-12-05T07:30:00            1800
#> 15 2026-12-05T07:30:00 2026-12-05T08:00:00            1800
#> 16 2026-12-05T08:00:00 2026-12-05T08:30:00            1800
#> 17 2026-12-05T08:30:00 2026-12-05T09:00:00            1800
#> 18 2026-12-05T09:00:00 2026-12-05T09:30:00            1800
#> 19 2026-12-05T09:30:00 2026-12-05T10:00:00            1800
#> 20 2026-12-05T10:00:00 2026-12-05T10:30:00            1800
#> 21 2026-12-05T10:30:00 2026-12-05T11:00:00            1800
#> 22 2026-12-05T11:00:00 2026-12-05T11:30:00            1800
#> 23 2026-12-05T11:30:00 2026-12-05T12:00:00            1800
#> 24 2026-12-05T12:00:00 2026-12-05T12:30:00            1800
#> 25 2026-12-05T12:30:00 2026-12-05T13:00:00            1800
#> 26 2026-12-05T13:00:00 2026-12-05T15:00:00            7200
#> 27 2026-12-05T15:00:00 2026-12-05T16:00:00            3600
#> 28 2026-12-05T16:00:00 2026-12-05T17:00:00            3600
#> 29 2026-12-05T17:00:00 2026-12-05T17:30:00            1800
#> 30 2026-12-05T17:30:00 2026-12-05T18:00:00            1800
#> 31 2026-12-05T18:00:00 2026-12-05T18:30:00            1800
#> 32 2026-12-05T18:30:00 2026-12-05T19:00:00            1800
#> 33 2026-12-05T19:00:00 2026-12-05T22:00:00           10800
#> 34 2026-12-05T22:00:00 2026-12-05T23:00:00            3600
#> 35 2026-12-05T23:00:00 2026-12-06T00:00:00            3600
#>                                                                 title
#> 1                                      On The Fly With Bonus Coverage
#> 2                                                          On The Fly
#> 3                                                          On The Fly
#> 4                                                          On The Fly
#> 5                                                          On The Fly
#> 6                                                          On The Fly
#> 7                                                          On The Fly
#> 8                                                          On The Fly
#> 9                                                          On The Fly
#> 10                                                         On The Fly
#> 11                                                         On The Fly
#> 12                                                         On The Fly
#> 13                                                         On The Fly
#> 14                                                         On The Fly
#> 15                                                         On The Fly
#> 16                                                         On The Fly
#> 17                                                         On The Fly
#> 18                                                         On The Fly
#> 19                                                         On The Fly
#> 20                                                         On The Fly
#> 21                                                         On The Fly
#> 22                                                         On The Fly
#> 23                                                         On The Fly
#> 24                                         USHL: Players First - Ep 1
#> 25                                                         On The Fly
#> 26                                                           NHL Game
#> 27 Never Offside with Julie & Cat - Ep 9 - Jeff Petry & Tyler Toffoli
#> 28            Never Offside with Julie & Cat - Ep 10 - Boomer Esiason
#> 29                      Tampa Bay Lightning: Recharge - Ep 1 Dig Deep
#> 30                  Tampa Bay Lightning: Recharge - Ep 2 Set the Tone
#> 31                                                          Top Shelf
#> 32                                        NHL Hockey Central Saturday
#> 33                               Regular Season Hockey on NHL Network
#> 34                                     On The Fly With Bonus Coverage
#> 35                                                         On The Fly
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
#> 12                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 13                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 14                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 15                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 16                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 17                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 18                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 19                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 20                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 21                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 22                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 23                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 24                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          USHL: Players First - Ep 1
#> 25                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#> 26                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   San Jose Sharks at New York Islanders on 12/4/2026 From UBS Arena
#> 27                                                                                          Julie, Cat, and Sydney are joined by their NHL husbands, Jeff Petry, Tyler Toffoli, and Matt Martin, to celebrate Friendsgiving. The guys go back and forth about game-day routines and superstitions, pregame meals, facing off against each other in the league, playoff successes, and Jeff's latest career venture. youth hockey coach! The group also takes fan questions, talks Thanksgiving foods, debates when it's acceptable to hang holiday decorations, and learns why Syd's father, former NFL quarterback and broadcaster Boomer Esiason, freezes jerseys in the postseason.
#> 28 Cat and Sydney are at NHL HQ in NYC and joined by Syd's father, former NFL MVP Boomer Esiason. Boomer shares stories from his standout playing and broadcasting career and his lifelong New York Rangers fandom. The conversation covers the origin of his jersey freezing superstition, his first meetings with Matt Martin and Matthew Schaefer, his role in facilitating his son-in-law's trade back to the Islanders, how Syd made Boomer turn down a Dancing With the Stars invite, and that time he installed an air conditioning unit with former Islanders owner Charles Wang. To wrap the show, the Never Offside crew presents Boomer with a few gifts. from the freezer!
#> 29                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           The Tampa Bay Lightning embark on a new journey. Join them behind the scenes as they reflect on last season's challenges and look forward to the future.�
#> 30                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 Go behind the scenes as the Tampa Bay Lightning, navigate the first month�of the season, Gage Goncalves spends quality time with�family and Nikita�Kucherov approaches�another historic milestone.�
#> 31                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           Top Shelf
#> 32                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         NHL Hockey Central Saturday
#> 33                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              Winnipeg Jets at Vegas Golden Knights on 12/5/2026 From T-Mobile Arena
#> 34                                                                                                                                                                                                                                                                                                                                                                                                                                           Missed the game? On The Fly conveniently recaps all games, every night. Post game interviews, highlights, expert analysis, and press conferences keep you in touch with the latest headlines after every game. (Live with bonus coverage)
#> 35                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          On The Fly
#>            houseNumber broadcastType broadcastStatus broadcastImageUrl
#> 1    H60SEAANA12042026            HD            LIVE      onthefly.png
#> 2     HOTF27R120426SOR            HD            LIVE      onthefly.png
#> 3      HOTF27R120426CC            HD                      onthefly.png
#> 4      HOTF27R120426CC            HD                      onthefly.png
#> 5      HOTF27R120426CC            HD                      onthefly.png
#> 6      HOTF27R120426CC            HD                      onthefly.png
#> 7      HOTF27R120426CC            HD                      onthefly.png
#> 8      HOTF27R120426CC            HD                      onthefly.png
#> 9      HOTF27R120426CC            HD                      onthefly.png
#> 10     HOTF27R120426CC            HD                      onthefly.png
#> 11     HOTF27R120426CC            HD                      onthefly.png
#> 12     HOTF27R120426CC            HD                      onthefly.png
#> 13     HOTF27R120426CC            HD                      onthefly.png
#> 14     HOTF27R120426CC            HD                      onthefly.png
#> 15     HOTF27R120426CC            HD                      onthefly.png
#> 16     HOTF27R120426CC            HD                      onthefly.png
#> 17     HOTF27R120426CC            HD                      onthefly.png
#> 18     HOTF27R120426CC            HD                      onthefly.png
#> 19     HOTF27R120426CC            HD                      onthefly.png
#> 20     HOTF27R120426CC            HD                      onthefly.png
#> 21     HOTF27R120426CC            HD                      onthefly.png
#> 22     HOTF27R120426CC            HD                      onthefly.png
#> 23     HOTF27R120426CC            HD                      onthefly.png
#> 24        HNHLUSHLEP01            HD                    nhlnetwork.png
#> 25     HOTF27R120426CC            HD                      onthefly.png
#> 26  H120SJSNYI12042026            HD                           nhl.png
#> 27  HNHLNEVOFFSIDES3E9            HD                    nhlnetwork.png
#> 28 HNHLNEVOFFSIDES3E10            HD                    nhlnetwork.png
#> 29       HTBLRCRGS8EP1            HD                    nhlnetwork.png
#> 30       HTBLRCRGS8EP2            HD                    nhlnetwork.png
#> 31       HTS27120526PT            HD                      topshelf.png
#> 32      HHCS27120526LV            HD            LIVE hockeycentral.png
#> 33  H180WPGVGK12052026            HD            LIVE           nhl.png
#> 34   H60PHIMIN12052026            HD            LIVE      onthefly.png
#> 35    HOTF27R120526LVA            HD            LIVE      onthefly.png
#> 
# }
```
