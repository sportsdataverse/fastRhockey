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
#> [1] "2026-12-26"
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
#> 1  2026-12-19
#> 2  2026-12-21
#> 3  2026-12-22
#> 4  2026-12-26
#> 5  2026-12-29
#> 6  2026-12-30
#> 7  2027-01-02
#> 8  2027-01-04
#> 9  2027-01-07
#> 10 2027-01-09
#>                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      games
#> 1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            2026020570, 20262027, 2, 2026-12-19, /gamecenter/tbl-vs-tor/2026/12/19/2026020570, 2026-12-20T00:00:00Z, -05:00, -05:00, 282, 581, N, A, CA, US, SN, The Spot, 21, 223, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, OFF, OK, 3, /fr/video/tbl-vs-tor-19-12-2026-resume-6409948121112, Scotiabank Arena, 14, TBL, 5, https://assets.nhle.com/logos/nhl/svg/TBL_light.svg, Tampa Bay Lightning, Lightning de Tampa Bay, Lightning, Tampa Bay, de Tampa Bay, 10, TOR, 1, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 3, REG, 3
#> 2                                                                                                                                                                                                                                      2026020585, 20262027, 2, 2026-12-21, /gamecenter/wsh-vs-tor/2026/12/21/2026020585, 2026-12-21T19:00:00Z, -05:00, -05:00, 329, 324, 549, 517, N, N, N, A, US, US, CA, US, ESPN+, NHLN, SN+, MNMT, 16, 35, 117, 409, https://assets.nhle.com/logos/broadcast/329-light.svg, https://assets.nhle.com/logos/broadcast/324-light.svg, https://assets.nhle.com/logos/broadcast/549-light.svg, NA, https://assets.nhle.com/logos/broadcast/329-dark.svg, https://assets.nhle.com/logos/broadcast/324-dark.svg, https://assets.nhle.com/logos/broadcast/549-dark.svg, NA, OFF, OK, 3, /video/wsh-at-tor-recap-6410008853112, /fr/video/wsh-vs-tor-21-12-2026-resume-6410008762112, Scotiabank Arena, 15, WSH, 3, https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg, Washington Capitals, Capitals de Washington, Capitals, Washington, de Washington, 10, TOR, 0, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 3, REG, 3
#> 3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              2026020595, 20262027, 2, 2026-12-22, /gamecenter/tor-vs-det/2026/12/22/2026020595, 2026-12-23T00:00:00Z, -05:00, -05:00, 282, 645, N, H, CA, US, SN, DSN, 21, 204, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, OFF, OK, 3, /video/tor-at-det-recap-6410072137112, /fr/video/tor-vs-det-22-12-2026-resume-6410073120112, Little Caesars Arena, 10, TOR, 3, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 17, DET, 6, https://assets.nhle.com/logos/nhl/svg/DET_light.svg, Detroit Red Wings, Red Wings de Detroit, Red Wings, Detroit, de Detroit, 3, REG, 3
#> 4                                             2026020604, 20262027, 2, 2026-12-26, /gamecenter/tor-vs-mtl/2026/12/26/2026020604, 2026-12-27T00:00:00Z, -05:00, -05:00, 282, 281, N, N, CA, CA, SN, TVAS, 21, 120, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, https://assets.nhle.com/logos/broadcast/281-light.svg, https://assets.nhle.com/logos/broadcast/282-dark.svg, https://assets.nhle.com/logos/broadcast/281-dark.svg, FUT, OK, https://www.ticketmaster.ca/event/310064FACAFA87E1?lang=en-ca&brand=canadiens&artistid=805975&wt.mc_id=NHL_TEAM_MTL_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_MTL&utm_content=SCOREBOARD_GM20, https://www.ticketmaster.ca/event/310064FACAFA87E1?lang=fr-ca&brand=canadiens&artistid=805975&wt.mc_id=NHL_TEAM_MTL_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_MTL&utm_content=SCOREBOARD_GM20, Centre Bell, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 8, MTL, 18-12-8, https://assets.nhle.com/logos/nhl/svg/MTL_light.svg, Montréal Canadiens, Canadiens de Montréal, Canadiens, Montréal, de Montréal
#> 5  2026020636, 20262027, 2, 2026-12-29, /gamecenter/tor-vs-ana/2026/12/29/2026020636, 2026-12-30T03:00:00Z, -05:00, -08:00, 282, 281, 786, 652, N, N, H, H, CA, CA, US, US, SN, TVAS, FOXLA+, Prime Video, 21, 120, 206, 331, en, NA, NA, NA, 282, NA, NA, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, https://assets.nhle.com/logos/broadcast/281-light.svg, NA, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, https://assets.nhle.com/logos/broadcast/281-dark.svg, NA, NA, FUT, OK, https://www.ticketmaster.com/event/090064EA32AB8DBA?brand=ducks&artistid=805893&wt.mc_id=NHL_TEAM_ANA_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_ANA&utm_content=SCOREBOARD_GM20, https://www.ticketmaster.com/event/090064EA32AB8DBA?brand=ducks&artistid=805893&wt.mc_id=NHL_TEAM_ANA_SCOREBOARD_GM20&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_ANA&utm_content=SCOREBOARD_GM20, Honda Center, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 24, ANA, 18-18-3, https://assets.nhle.com/logos/nhl/svg/ANA_light.svg, Anaheim Ducks, Ducks d'Anaheim, Ducks, Anaheim, d'Anaheim
#> 6                                                                                                                                                                                                                     2026020641, 20262027, 2, 2026-12-30, /gamecenter/tor-vs-lak/2026/12/30/2026020641, 2026-12-31T03:00:00Z, -05:00, -08:00, 288, 651, A, H, CA, US, SNO, ABTV , 31, 202, 282, NA, FUT, OK, https://www.axs.com/events/1457754/la-kings-vs-toronto-maple-leafs-tickets?skin=lakings&cpch=LAKSCHED&cpdn=website&cpdate=LAK261230&cpsrc=single-game&utm_source=LAKSCHED&utm_medium=website&utm_campaign=single-game&utm_content=LAK261230&tags=LAKWEB, https://www.axs.com/events/1457754/la-kings-vs-toronto-maple-leafs-tickets?skin=lakings&cpch=LAKSCHED&cpdn=website&cpdate=LAK261230&cpsrc=single-game&utm_source=LAKSCHED&utm_medium=website&utm_campaign=single-game&utm_content=LAK261230&tags=LAKWEB, Crypto.com Arena, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 26, LAK, 15-17-3, https://assets.nhle.com/logos/nhl/svg/LAK_light.svg, Los Angeles Kings, Kings de Los Angeles, Kings, Los Angeles, de Los Angeles
#> 7                                                                                                                                                                       2026020663, 20262027, 2, 2027-01-02, /gamecenter/tor-vs-sjs/2027/01/02/2026020663, 2027-01-03T00:00:00Z, -05:00, -08:00, 282, 314, N, H, CA, US, SN, NBCSCA, 21, 406, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.com/event/1C0064E79B289C68?brand=sharks&artistid=806018&wt.mc_id=NHL_TEAM_SJS_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_SJS&utm_content=SCOREBOARD_GM21, https://www.ticketmaster.com/event/1C0064E79B289C68?brand=sharks&artistid=806018&wt.mc_id=NHL_TEAM_SJS_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_SJS&utm_content=SCOREBOARD_GM21, SAP Center at San Jose, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 28, SJS, 19-18-3, https://assets.nhle.com/logos/nhl/svg/SJS_light.svg, San Jose Sharks, Sharks de San Jose, Sharks, San Jose, de San Jose
#> 8                                                                                                                                                                                       2026020676, 20262027, 2, 2027-01-04, /gamecenter/tor-vs-wsh/2027/01/04/2026020676, 2027-01-05T00:30:00Z, -05:00, -05:00, 549, 517, N, H, CA, US, SN+, MNMT, 117, 409, https://assets.nhle.com/logos/broadcast/549-light.svg, NA, https://assets.nhle.com/logos/broadcast/549-dark.svg, NA, FUT, OK, https://www.ticketmaster.com/event/150064F035ECE5BE?brand=capitals&artistid=806039&wt.mc_id=NHL_TEAM_WSH_SCOREBOARD_GM22&utm_source=club_scoreboard&utm_medium=web_organic&utm_campaign=2627sgb_cb0104tm, https://www.ticketmaster.com/event/150064F035ECE5BE?brand=capitals&artistid=806039&wt.mc_id=NHL_TEAM_WSH_SCOREBOARD_GM22&utm_source=club_scoreboard&utm_medium=web_organic&utm_campaign=2627sgb_cb0104tm, Capital One Arena, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 15, WSH, 19-15-0, https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg, Washington Capitals, Capitals de Washington, Capitals, Washington, de Washington
#> 9                                                                                                                                                                                                                                                                                              2026020697, 20262027, 2, 2027-01-07, /gamecenter/tor-vs-phi/2027/01/07/2026020697, 2027-01-08T00:00:00Z, -05:00, -05:00, 293, 322, A, H, CA, US, TSN4, NBCSP, 137, 402, FUT, OK, https://www.ticketmaster.com/event/300064EEEE13E03A?brand=flyers&artistid=806000&wt.mc_id=NHL_TEAM_PHI_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_PHI&utm_content=SCOREBOARD_GM21, https://www.ticketmaster.com/event/300064EEEE13E03A?brand=flyers&artistid=806000&wt.mc_id=NHL_TEAM_PHI_SCOREBOARD_GM21&utm_source=NHL.com&utm_medium=client&utm_campaign=NHL_TEAM_PHI&utm_content=SCOREBOARD_GM21, Xfinity Mobile Arena, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto, 4, PHI, 15-17-7, https://assets.nhle.com/logos/nhl/svg/PHI_light.svg, Philadelphia Flyers, Flyers de Philadelphie, Flyers, Philadelphia, de Philadelphie
#> 10                                                                                                                                    2026020713, 20262027, 2, 2027-01-09, /gamecenter/phi-vs-tor/2027/01/09/2026020713, 2027-01-10T00:00:00Z, -05:00, -05:00, 282, 322, N, A, CA, US, SN, NBCSP, 21, 402, en, NA, 282, NA, https://assets.nhle.com/logos/broadcast/282-light.svg, NA, https://assets.nhle.com/logos/broadcast/282-dark.svg, NA, FUT, OK, https://www.ticketmaster.ca/event/100064FECC56F5B2?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM23&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM23, https://www.ticketmaster.ca/event/100064FECC56F5B2?brand=torontomapleleafs&artistid=806033&wt.mc_id=NHL_TEAM_TOR_SCOREBOARD_GM23&utm_source=NHL.com&utm_medium=client_PM&utm_campaign=NHL_TEAM_TOR&utm_content=SCOREBOARD_GM23, Scotiabank Arena, 4, PHI, 15-17-7, https://assets.nhle.com/logos/nhl/svg/PHI_light.svg, Philadelphia Flyers, Flyers de Philadelphie, Flyers, Philadelphia, de Philadelphie, 10, TOR, 12-21-6, https://assets.nhle.com/logos/nhl/svg/TOR_light.svg, Toronto Maple Leafs, Maple Leafs de Toronto, Maple Leafs, Toronto, de Toronto
#> 
# }
```
