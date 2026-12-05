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
#> [1] "2026-12-05"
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
#> 1  2026-11-28
#> 2  2026-11-30
#> 3  2026-12-03
#> 4  2026-12-05
#> 5  2026-12-09
#> 6  2026-12-12
#> 7  2026-12-13
#> 8  2026-12-15
#> 9  2026-12-17
#> 10 2026-12-19
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       games
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         2026020420, 20262027, 2, 2026-11-28, /gamecenter/tor-vs-pit/2026/11/28/2026020420, 2026-11-29T00:00:00Z, -05:00, -05:00, 282, 528, N, H, CA, US, SN, SN-PIT, 21, 397, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, OFF, OK, 4, /video/tor-at-pit-recap-6408997554112, /fr/video/tor-vs-pit-28-11-2026-resume-6408997272112, PPG Paints Arena, 10, TOR, 2, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 5, PIT, 3, https://assets.nhle.com/logos/nhl/svg/PIT_light.svg, Pittsburgh Penguins, Penguins de Pittsburgh, Penguins, Pittsburgh, de Pittsburgh, 4, OT, 3
#> 2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      2026020433, 20262027, 2, 2026-11-30, /gamecenter/phi-vs-tor/2026/11/30/2026020433, 2026-12-01T00:30:00Z, -05:00, -05:00, 549, 322, N, A, CA, US, SN+, NBCSP, 117, 402, https://assets.nhle.com/logos/broadcast/549-light.svg, NA, https://assets.nhle.com/logos/broadcast/549-dark.svg, NA, OFF, OK, 3, /video/phi-at-tor-recap-6409069707112, /fr/video/phi-vs-tor-30-11-2026-resume-6409070793112, Scotiabank Arena, 4, PHI, 2, https://assets.nhle.com/logos/nhl/svg/PHI_light.svg, Philadelphia Flyers, Flyers de Philadelphie, Flyers, Philadelphia, de Philadelphie, 10, TOR, 3, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 3, REG, 3
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  2026020448, 20262027, 2, 2026-12-03, /gamecenter/fla-vs-tor/2026/12/03/2026020448, 2026-12-04T00:00:00Z, -05:00, -05:00, 281, 293, 521, N, H, A, CA, CA, US, TVAS, TSN4, SCRIPPS, 120, 137, 657, https://assets.nhle.com/logos/broadcast/281-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/281-dark.svg, NA, NA, OFF, OK, 3, /fr/video/fla-vs-tor-03-12-2026-resume-6409247215112, Scotiabank Arena, 13, FLA, 2, https://assets.nhle.com/logos/nhl/svg/FLA_light.svg, Florida Panthers, Panthers de la Floride, Panthers, Florida, de la Floride, 10, TOR, 1, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 3, REG, 3
#> 4                                                                           2026020471, 20262027, 2, 2026-12-05, /gamecenter/tor-vs-car/2026/12/05/2026020471, 2026-12-06T00:00:00Z, -05:00, -05:00, 282, 754, 784, 646, N, H, H, H, CA, US, US, US, SN, HHN, WRAL, CARNHL, 21, 207, 212, 434, en, NA, NA, NA, 282, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, NA, NA, FUT, OK, https://www.ticketmaster.com/event/2D0064F4BD7DD208?brand=carolinahurricanes&artistid=805908&wt.mc_id=NHL_TEAM_CAR_SCOREBOARD_GM13&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_CAR&utm_content=SCOREBOARD_GM13, https://www.ticketmaster.com/event/2D0064F4BD7DD208?brand=carolinahurricanes&artistid=805908&wt.mc_id=NHL_TEAM_CAR_SCOREBOARD_GM13&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_CAR&utm_content=SCOREBOARD_GM13, Lenovo Center, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 12, CAR, 21-4-3, https://assets.nhle.com/logos/nhl/svg/CAR_light.svg, Carolina Hurricanes, Hurricanes de la Caroline, Hurricanes, Carolina, de la Caroline
#> 5                                                                                                                                                                                                2026020497, 20262027, 2, 2026-12-09, /gamecenter/tor-vs-dal/2026/12/09/2026020497, 2026-12-10T00:30:00Z, -05:00, -06:00, 548, 652, 23, N, H, H, CA, US, US, Prime, Prime Video, KDFI, 116, 331, 610, https://assets.nhle.com/logos/broadcast/548-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/548-dark.svg, NA, NA, FUT, OK, https://www.ticketmaster.com/event/0C0064EDD6129D2F?brand=dallas_stars&wt.mc_id=NHL_TEAM_DAL_SCOREBOARD_GM17&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_DAL&utm_content=SCOREBOARD_GM17, https://www.ticketmaster.com/event/0C0064EDD6129D2F?brand=dallas_stars&wt.mc_id=NHL_TEAM_DAL_SCOREBOARD_GM17&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_DAL&utm_content=SCOREBOARD_GM17, American Airlines Center, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 25, DAL, 17-9-2, https://assets.nhle.com/logos/nhl/svg/DAL_light.svg, Dallas Stars, Stars de Dallas, Stars, Dallas, de Dallas
#> 6                                                                                                                                                        2026020519, 20262027, 2, 2026-12-12, /gamecenter/vgk-vs-tor/2026/12/12/2026020519, 2026-12-13T00:00:00Z, -05:00, -05:00, 282, 521, N, A, CA, US, SN, SCRIPPS, 21, 657, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD21F8BE?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM19&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM19, https://www.ticketmaster.ca/event/100064FECD21F8BE?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM19&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM19, Scotiabank Arena, 54, VGK, 17-7-6, https://assets.nhle.com/logos/nhl/svg/VGK_light.svg, Vegas Golden Knights, Golden Knights de Vegas, Golden Knights, Vegas, de Vegas, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 7  2026020529, 20262027, 2, 2026-12-13, /gamecenter/ana-vs-tor/2026/12/13/2026020529, 2026-12-14T00:00:00Z, -05:00, -05:00, 282, 281, 786, 652, N, N, A, A, CA, CA, US, US, SN, TVAS, FOXLA+, Prime Video, 107, 120, 206, 331, 282, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, https://assets.nhle.com/logos/broadcast/281-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, https://assets.nhle.com/logos/broadcast/281-dark.svg, NA, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD26F8E1?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM20, https://www.ticketmaster.ca/event/100064FECD26F8E1?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM20, Scotiabank Arena, 24, ANA, 12-15-2, https://assets.nhle.com/logos/nhl/svg/ANA_light.svg, Anaheim Ducks, Ducks d'Anaheim, Ducks, Anaheim, d'Anaheim, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 8                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        2026020544, 20262027, 2, 2026-12-15, /gamecenter/tor-vs-min/2026/12/15/2026020544, 2026-12-16T01:00:00Z, -05:00, -06:00, 293, 758, 648, A, H, H, CA, US, US, TSN4, Wild+, MINNHL, 137, 211, 436, FUT, OK, https://mnwild.co/5gzrpphx, https://mnwild.co/5gzrpphx, Grand Casino Arena, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 30, MIN, 20-5-6, https://assets.nhle.com/logos/nhl/svg/MIN_light.svg, Minnesota Wild, Wild du Minnesota, Wild, Minnesota, du Minnesota
#> 9                  2026020553, 20262027, 2, 2026-12-17, /gamecenter/tor-vs-njd/2026/12/17/2026020553, 2026-12-18T00:30:00Z, -05:00, -05:00, 329, 391, 574, 293, N, N, N, A, US, US, US, CA, ESPN+, HULU, Disney+, TSN4, 16, 17, 21, 137, https://assets.nhle.com/logos/broadcast/329-light.svg, https://assets.nhle.com/logos/broadcast/391-light.svg, https://assets.nhle.com/logos/broadcast/574-light.svg, NA, https://assets.nhle.com/logos/broadcast/329-dark.svg, https://assets.nhle.com/logos/broadcast/391-dark.svg, https://assets.nhle.com/logos/broadcast/574-dark.svg, NA, FUT, OK, https://www.ticketmaster.com/event/020064F091EA9D19?brand=devils&artistid=805982&wt.mc_id=NHL_TEAM_NJD_SCOREBOARD_GM19&camefrom=CFC_DEVILS_NHL_TEAM_NJD_SCOREBOARD_GM19, https://www.ticketmaster.com/event/020064F091EA9D19?brand=devils&artistid=805982&wt.mc_id=NHL_TEAM_NJD_SCOREBOARD_GM19&camefrom=CFC_DEVILS_NHL_TEAM_NJD_SCOREBOARD_GM19, Prudential Center, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 1, NJD, 21-8-0, https://assets.nhle.com/logos/nhl/svg/NJD_light.svg, New Jersey Devils, Devils du New Jersey, Devils, New Jersey, du New Jersey
#> 10                                                                                                                                                     2026020570, 20262027, 2, 2026-12-19, /gamecenter/tbl-vs-tor/2026/12/19/2026020570, 2026-12-20T00:00:00Z, -05:00, -05:00, 282, 581, N, A, CA, US, SN, The Spot, 21, 223, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECD2BF8EC?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM21, https://www.ticketmaster.ca/event/100064FECD2BF8EC?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM21, Scotiabank Arena, 14, TBL, 17-8-2, https://assets.nhle.com/logos/nhl/svg/TBL_light.svg, Tampa Bay Lightning, Lightning de Tampa Bay, Lightning, Tampa Bay, de Tampa Bay, 10, TOR, 11-15-4, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 
# }
```
