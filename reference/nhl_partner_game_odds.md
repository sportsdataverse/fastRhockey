# **NHL Partner Game Odds**

Returns partner game odds data for a country code.

## Usage

``` r
nhl_partner_game_odds(country_code = "US")
```

## Arguments

- country_code:

  Two-letter country code (e.g., "US", "CA"). Default "US".

## Value

Returns a list with game odds data.

## Examples

``` r
# \donttest{
try(nhl_partner_game_odds())
#> $currentOddsDate
#> [1] "2026-12-26"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-27T03:00:37Z"
#> 
#> $bettingPartner
#> $bettingPartner$partnerId
#> [1] 9
#> 
#> $bettingPartner$country
#> [1] "USA"
#> 
#> $bettingPartner$name
#> [1] "DraftKings"
#> 
#> $bettingPartner$imageUrl
#> [1] "https://assets.nhle.com/betting_partner/draftkings.svg"
#> 
#> $bettingPartner$siteUrl
#> [1] "https://dksb.sng.link/As9kz/3i4d?_dl=https%3A%2F%2Fsportsbook.draftkings.com%2Fgateway%3Fs%3D333653091&pcid=427326&psn=1320&pcn=NHL&pscn=OddsWidget&pcrn=NoOffer&pscid=SP&wpcid=427326&wpsrc=1320&wpcn=NHL&wpscn=OddsWidget&wpcrn=NoOffer&wpscid=SP&_forward_params=1"
#> 
#> $bettingPartner$bgColor
#> [1] "#000000"
#> 
#> $bettingPartner$textColor
#> [1] "#FFFFFF"
#> 
#> $bettingPartner$accentColor
#> [1] "#FFFFFF"
#> 
#> 
#> $games
#>        gameId gameType         startTimeUTC homeTeam.id homeTeam.abbrev
#> 1  2026020601        2 2026-12-26T23:00:00Z          13             FLA
#> 2  2026020602        2 2026-12-27T00:00:00Z           6             BOS
#> 3  2026020603        2 2026-12-27T00:00:00Z           7             BUF
#> 4  2026020604        2 2026-12-27T00:00:00Z           8             MTL
#> 5  2026020605        2 2026-12-27T01:00:00Z          15             WSH
#> 6  2026020606        2 2026-12-27T00:00:00Z          12             CAR
#> 7  2026020607        2 2026-12-27T00:00:00Z          18             NSH
#> 8  2026020608        2 2026-12-27T00:00:00Z          30             MIN
#> 9  2026020609        2 2026-12-27T03:00:00Z          20             CGY
#> 10 2026020610        2 2026-12-27T03:00:00Z          26             LAK
#> 11 2026020611        2 2026-12-27T03:00:00Z          28             SJS
#>                                                    homeTeam.logo
#> 1            https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 2            https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 3            https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 4            https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 6            https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 7            https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 8            https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#> 9            https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 10           https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#> 11           https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#>                                                                                                                                                       homeTeam.odds
#> 1    MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 11000, -425, -200, 130, -920, -3000, Draw, , O5.5, -3.5, , 
#> 2    PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 250, 110, 10000, -575, -1300, -5000, -3.5, O5.5, Draw, , , 
#> 3       MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 450, -450, 114, 124, -920, -3500, Draw, , O6.5, -2.5, , 
#> 4      OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -230, 110, 215, -475, -205, -1750, O4.5, -1.5, Draw, , , 
#> 5  PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -145, -800, -1850, 700, -105, -10000, -2.5, , , Draw, O10.5, 
#> 6       MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -310, 150, 320, 130, -810, -2200, , -2.5, Draw, O7.5, , 
#> 7      MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 300, -350, 120, -850, 124, -20000, Draw, , -1.5, , O4.5, 
#> 8         OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 200, 140, 125, 470, -180, -248, O5.5, Draw, , -1.5, , 
#> 9                                      MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 290, 136, -180, 100, -110, Draw, -1.5, , , O6.5
#> 10                                      MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, 100, 110, -250, 285, 155, , O6.5, +1.5, Draw, 
#> 11                                      OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, 102, 140, 280, 210, -180, O6.5, , Draw, , +1.5
#>    homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1               Panthers          14             TBL
#> 2                 Bruins           2             NYI
#> 3                 Sabres           1             NJD
#> 4              Canadiens          10             TOR
#> 5               Capitals          29             CBJ
#> 6             Hurricanes           5             PIT
#> 7              Predators          17             DET
#> 8                   Wild          52             WPG
#> 9                 Flames          23             VAN
#> 10                 Kings          68             UTA
#> 11                Sharks          54             VGK
#>                                          awayTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#>                                                                                                                                                     awayTeam.odds
#> 1   MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 11000, 45000, 154, -166, 550, 1200, Draw, , U5.5, +3.5, , 
#> 2  PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -345, -140, 10000, 40000, 700, 1600, +3.5, U5.5, Draw, , , 
#> 3     MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 450, 1800, -145, -160, 550, 1300, Draw, , U6.5, +2.5, , 
#> 4       OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 175, -140, 215, 325, 1400, 850, U4.5, +1.5, Draw, , , 
#> 5     PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 114, 3000, 900, 700, -125, 2000, +2.5, , , Draw, U10.5, 
#> 6     MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 1500, -195, 320, -166, 500, 1000, , +2.5, Draw, U7.5, , 
#> 7     MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 300, 4500, -154, 520, -160, 2500, Draw, , +1.5, , U4.5, 
#> 8       OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -270, 140, 370, -750, 140, 185, U5.5, Draw, , +1.5, , 
#> 9                                    MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 290, -162, 150, 205, -110, Draw, +1.5, , , U6.5
#> 10                                   MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, -120, -130, 205, 285, 135, , U6.5, -1.5, Draw, 
#> 11                                   OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -122, -166, 280, 100, 150, U6.5, , Draw, , -1.5
#>    awayTeam.name.default
#> 1              Lightning
#> 2              Islanders
#> 3                 Devils
#> 4            Maple Leafs
#> 5           Blue Jackets
#> 6               Penguins
#> 7              Red Wings
#> 8                   Jets
#> 9                Canucks
#> 10               Mammoth
#> 11        Golden Knights
#> 
# }
```
