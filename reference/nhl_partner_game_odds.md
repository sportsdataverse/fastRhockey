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
#> [1] "2026-12-26T22:30:38Z"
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
#>                                                                                                                     homeTeam.odds
#> 1     MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 265, 155, 114, 225, -105, Draw, , O6.5, -1.5, 
#> 2    PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, 185, -102, 265, 130, -130, -1.5, O6.5, Draw, , 
#> 3    MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 285, 170, -118, -205, 124, Draw, , O6.5, +1.5, 
#> 4     OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, 110, 160, 295, -148, 110, O6.5, -1.5, Draw, , 
#> 5    PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 130, -110, -185, 310, 110, -1.5, , , Draw, O6.5
#> 6  MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, -185, -135, 350, -102, -375, , -1.5, Draw, O6.5, 
#> 7     MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, 280, 125, 180, -135, 114, Draw, , -1.5, , O6.5
#> 8    OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, 110, 290, -120, 114, -218, O6.5, Draw, , -1.5, 
#> 9    MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 295, 136, -180, 100, -105, Draw, -1.5, , , O6.5
#> 10    MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, 110, 110, -250, 275, 160, , O6.5, +1.5, Draw, 
#> 11   OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -105, 140, 285, 205, -175, O6.5, , Draw, , +1.5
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
#>                                                                                                                    awayTeam.odds
#> 1  MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 265, 140, -135, -278, -115, Draw, , U6.5, +1.5, 
#> 2   PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, -225, -118, 265, 170, 110, +1.5, U6.5, Draw, , 
#> 3   MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 285, 120, -102, 170, -148, Draw, , U6.5, -1.5, 
#> 4   OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, -130, -192, 295, 124, 190, U6.5, +1.5, Draw, , 
#> 5   PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, -155, 225, 154, 310, -130, +1.5, , , Draw, U6.5
#> 6    MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, 380, 114, 350, -118, 295, , +1.5, Draw, U6.5, 
#> 7   MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, 280, 170, -218, 114, -135, Draw, , +1.5, , U6.5
#> 8   OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, -130, 290, 255, -135, 180, U6.5, Draw, , +1.5, 
#> 9   MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 295, -162, 150, 205, -115, Draw, +1.5, , , U6.5
#> 10  MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, -130, -130, 205, 275, 130, , U6.5, -1.5, Draw, 
#> 11  OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -115, -166, 285, 105, 145, U6.5, , Draw, , -1.5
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
