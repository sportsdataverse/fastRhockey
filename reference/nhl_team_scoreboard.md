# **NHL Team Scoreboard**

Returns current scoreboard information for a specific team, including
upcoming and recent games.

## Usage

``` r
nhl_team_scoreboard(team_abbr)
```

## Arguments

- team_abbr:

  Three-letter team abbreviation (e.g., "TOR", "BOS")

## Value

A named list of data frames: `gamesByDate`.

**gamesByDate**

|          |           |                                       |
|----------|-----------|---------------------------------------|
| col_name | types     | description                           |
| date     | character | Date the games are scheduled for.     |
| games    | list      | List of games scheduled on that date. |

## Examples

``` r
# \donttest{
  try(nhl_team_scoreboard(team_abbr = "TOR"))
#> $focusedDate
#> [1] "2026-12-12"
#> 
#> $focusedDateCount
#> [1] 10
#> 
#> $clubTimeZone
#> [1] "America/Toronto"
#> 
#> $clubUTCOffset
#> [1] "-05:00"
#> 
#> $clubScheduleLink
#> [1] "/mapleleafs/schedule"
#> 
#> $gamesByDate
#>          date
#> 1  2026-12-03
#> 2  2026-12-05
#> 3  2026-12-09
#> 4  2026-12-12
#> 5  2026-12-13
#> 6  2026-12-15
#> 7  2026-12-17
#> 8  2026-12-19
#> 9  2026-12-21
#> 10 2026-12-22
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       games
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  2026020448, 20262027, 2, 2026-12-03, /gamecenter/fla-vs-tor/2026/12/03/2026020448, 2026-12-04T00:00:00Z, -05:00, -05:00, 281, 293, 521, N, H, A, CA, CA, US, TVAS, TSN4, SCRIPPS, 120, 137, 657, https://assets.nhle.com/logos/broadcast/281-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/281-dark.svg, NA, NA, OFF, OK, 3, /fr/video/fla-vs-tor-03-12-2026-resume-6409247215112, Scotiabank Arena, 13, FLA, 2, https://assets.nhle.com/logos/nhl/svg/FLA_light.svg, Florida Panthers, Panthers de la Floride, Panthers, Florida, de la Floride, 10, TOR, 1, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 3, REG, 3
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                          2026020471, 20262027, 2, 2026-12-05, /gamecenter/tor-vs-car/2026/12/05/2026020471, 2026-12-06T00:00:00Z, -05:00, -05:00, 282, 754, 784, 646, N, H, H, H, CA, US, US, US, SN, HHN, WRAL, CARNHL, 21, 207, 212, 434, en, NA, NA, NA, 282, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, NA, NA, OFF, OK, 4, /video/tor-at-car-recap-6409336587112, /fr/video/tor-vs-car-05-12-2026-resume-6409334747112, Lenovo Center, 10, TOR, 3, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 12, CAR, 4, https://assets.nhle.com/logos/nhl/svg/CAR_light.svg, Carolina Hurricanes, Hurricanes de la Caroline, Hurricanes, Carolina, de la Caroline, 4, OT, 3
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  2026020497, 20262027, 2, 2026-12-09, /gamecenter/tor-vs-dal/2026/12/09/2026020497, 2026-12-10T00:30:00Z, -05:00, -06:00, 548, 652, 23, N, H, H, CA, US, US, Prime, Prime Video, KDFI, 116, 331, 610, https://assets.nhle.com/logos/broadcast/548-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/548-dark.svg, NA, NA, OFF, OK, 3, /video/tor-at-dal-recap-6409495810112, /fr/video/tor-vs-dal-09-12-2026-resume-6409495140112, American Airlines Center, 10, TOR, 0, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 25, DAL, 3, https://assets.nhle.com/logos/nhl/svg/DAL_light.svg, Dallas Stars, Stars de Dallas, Stars, Dallas, de Dallas, 3, REG, 3
#> 4                                                                                                                                                        2026020519, 20262027, 2, 2026-12-12, /gamecenter/vgk-vs-tor/2026/12/12/2026020519, 2026-12-13T00:00:00Z, -05:00, -05:00, 282, 521, N, A, CA, US, SN, SCRIPPS, 21, 657, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD21F8BE?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM19&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM19, https://www.ticketmaster.ca/event/100064FECD21F8BE?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM19&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM19, Scotiabank Arena, 54, VGK, 19-8-6, https://assets.nhle.com/logos/nhl/svg/VGK_light.svg, Vegas Golden Knights, Golden Knights de Vegas, Golden Knights, Vegas, de Vegas, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 5  2026020529, 20262027, 2, 2026-12-13, /gamecenter/ana-vs-tor/2026/12/13/2026020529, 2026-12-14T00:00:00Z, -05:00, -05:00, 282, 281, 786, 652, N, N, A, A, CA, CA, US, US, SN, TVAS, FOXLA+, Prime Video, 107, 120, 206, 331, 282, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, https://assets.nhle.com/logos/broadcast/281-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, https://assets.nhle.com/logos/broadcast/281-dark.svg, NA, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD26F8E1?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM20, https://www.ticketmaster.ca/event/100064FECD26F8E1?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM20, Scotiabank Arena, 24, ANA, 15-16-2, https://assets.nhle.com/logos/nhl/svg/ANA_light.svg, Anaheim Ducks, Ducks d'Anaheim, Ducks, Anaheim, d'Anaheim, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 6                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        2026020544, 20262027, 2, 2026-12-15, /gamecenter/tor-vs-min/2026/12/15/2026020544, 2026-12-16T01:00:00Z, -05:00, -06:00, 293, 758, 648, A, H, H, CA, US, US, TSN4, Wild+, MINNHL, 137, 211, 436, FUT, OK, https://mnwild.co/5gzrpphx, https://mnwild.co/5gzrpphx, Grand Casino Arena, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 30, MIN, 21-7-6, https://assets.nhle.com/logos/nhl/svg/MIN_light.svg, Minnesota Wild, Wild du Minnesota, Wild, Minnesota, du Minnesota
#> 7                  2026020553, 20262027, 2, 2026-12-17, /gamecenter/tor-vs-njd/2026/12/17/2026020553, 2026-12-18T00:30:00Z, -05:00, -05:00, 329, 391, 574, 293, N, N, N, A, US, US, US, CA, ESPN+, HULU, Disney+, TSN4, 16, 17, 21, 137, https://assets.nhle.com/logos/broadcast/329-light.svg, https://assets.nhle.com/logos/broadcast/391-light.svg, https://assets.nhle.com/logos/broadcast/574-light.svg, NA, https://assets.nhle.com/logos/broadcast/329-dark.svg, https://assets.nhle.com/logos/broadcast/391-dark.svg, https://assets.nhle.com/logos/broadcast/574-dark.svg, NA, FUT, OK, https://www.ticketmaster.com/event/020064F091EA9D19?brand=devils&artistid=805982&wt.mc_id=NHL_TEAM_NJD_SCOREBOARD_GM19&camefrom=CFC_DEVILS_NHL_TEAM_NJD_SCOREBOARD_GM19, https://www.ticketmaster.com/event/020064F091EA9D19?brand=devils&artistid=805982&wt.mc_id=NHL_TEAM_NJD_SCOREBOARD_GM19&camefrom=CFC_DEVILS_NHL_TEAM_NJD_SCOREBOARD_GM19, Prudential Center, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 1, NJD, 24-8-0, https://assets.nhle.com/logos/nhl/svg/NJD_light.svg, New Jersey Devils, Devils du New Jersey, Devils, New Jersey, du New Jersey
#> 8                                                                                                                                                     2026020570, 20262027, 2, 2026-12-19, /gamecenter/tbl-vs-tor/2026/12/19/2026020570, 2026-12-20T00:00:00Z, -05:00, -05:00, 282, 581, N, A, CA, US, SN, The Spot, 21, 223, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD2BF8EC?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM21, https://www.ticketmaster.ca/event/100064FECD2BF8EC?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM21, Scotiabank Arena, 14, TBL, 17-10-3, https://assets.nhle.com/logos/nhl/svg/TBL_light.svg, Tampa Bay Lightning, Lightning de Tampa Bay, Lightning, Tampa Bay, de Tampa Bay, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 9                          2026020585, 20262027, 2, 2026-12-21, /gamecenter/wsh-vs-tor/2026/12/21/2026020585, 2026-12-21T19:00:00Z, -05:00, -05:00, 324, 549, 517, N, N, A, US, CA, US, NHLN, SN+, MNMT, 35, 117, 409, https://assets.nhle.com/logos/broadcast/324-light.svg, https://assets.nhle.com/logos/broadcast/549-light.svg, NA, https://assets.nhle.com/logos/broadcast/324-dark.svg, https://assets.nhle.com/logos/broadcast/549-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD32F90A?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM22&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM22, https://www.ticketmaster.ca/event/100064FECD32F90A?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM22&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM22, Scotiabank Arena, 15, WSH, 16-13-0, https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg, Washington Capitals, Capitals de Washington, Capitals, Washington, de Washington, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 10                                                                                                                                                                                   2026020595, 20262027, 2, 2026-12-22, /gamecenter/tor-vs-det/2026/12/22/2026020595, 2026-12-23T00:00:00Z, -05:00, -05:00, 282, 645, N, H, CA, US, SN, DSN, 21, 204, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.com/event/080064EED80B801D?brand=redwings&artistid=805938&wt.mc_id=NHL_TEAM_DET_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_DET&utm_content=SCOREBOARD_GM21, https://www.ticketmaster.com/event/080064EED80B801D?brand=redwings&artistid=805938&wt.mc_id=NHL_TEAM_DET_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_DET&utm_content=SCOREBOARD_GM21, Little Caesars Arena, 10, TOR, 11-16-5, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 17, DET, 10-17-3, https://assets.nhle.com/logos/nhl/svg/DET_light.svg, Detroit Red Wings, Red Wings de Detroit, Red Wings, Detroit, de Detroit
#> 
# }
```
