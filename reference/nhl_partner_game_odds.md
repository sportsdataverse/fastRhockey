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
#> [1] "2026-12-22"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-23T05:00:38Z"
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
#> 1  2026020590        2 2026-12-23T00:00:00Z          14             TBL
#> 2  2026020591        2 2026-12-23T00:00:00Z           2             NYI
#> 3  2026020592        2 2026-12-23T00:00:00Z           3             NYR
#> 4  2026020593        2 2026-12-23T00:00:00Z           5             PIT
#> 5  2026020594        2 2026-12-23T00:00:00Z          29             CBJ
#> 6  2026020595        2 2026-12-23T00:00:00Z          17             DET
#> 7  2026020596        2 2026-12-23T01:00:00Z          18             NSH
#> 8  2026020597        2 2026-12-23T01:00:00Z          25             DAL
#> 9  2026020598        2 2026-12-23T01:00:00Z          30             MIN
#> 10 2026020599        2 2026-12-23T02:40:00Z          55             SEA
#> 11 2026020600        2 2026-12-23T02:30:00Z          24             ANA
#>                                          homeTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/ANA_light.svg
#>                                                                                                                                                       homeTeam.odds
#> 1       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -135, 290, -215, 1600, 195, 1000, O2.5, , +1.5, , Draw, 
#> 2  MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -4800, -125, 165, -1600, 1200, -2e+05, , -2.5, O7.5, , Draw, 
#> 3       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 105, -620, 135, 425, -390, -2500, O6.5, , -1.5, Draw, , 
#> 4         PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -160, 145, 600, 135, 230, -105, +1.5, O8.5, , Draw, , 
#> 5         MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 105, -445, -105, 110, 285, 115, , +1.5, O8.5, Draw, , 
#> 6   PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 750, -2800, -154, 850, -1000, -80000, -2.5, , O5.5, Draw, , 
#> 7         MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -130, -200, 160, 550, 180, 340, , +1.5, O5.5, , Draw, 
#> 8  MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -10000, 140, -160, 3500, -8000, -4000, , -3.5, O7.5, Draw, , 
#> 9    OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -175, 220, 650, 60000, 25000, 1200, O12.5, +5.5, , Draw, , 
#> 10      MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 350, -195, -145, 1700, 210, 1100, , O6.5, +1.5, , Draw, 
#> 11     PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 120, -120, -660, -265, 240, -7000, -1.5, O4.5, , , Draw, 
#>    homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1              Lightning          19             STL
#> 2              Islanders           6             BOS
#> 3                Rangers           1             NJD
#> 4               Penguins           7             BUF
#> 5           Blue Jackets           8             MTL
#> 6              Red Wings          10             TOR
#> 7              Predators          52             WPG
#> 8                  Stars          20             CGY
#> 9                   Wild          26             LAK
#> 10                Kraken          28             SJS
#> 11                 Ducks          54             VGK
#>                                          awayTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#>                                                                                                                                                       awayTeam.odds
#> 1       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 105, -410, 165, -195, 195, -2200, U2.5, , -1.5, , Draw, 
#> 2     MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 1600, -105, -215, 9000, 1200, 5000, , +2.5, U7.5, , Draw, 
#> 3       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -135, 400, -175, 425, 1600, 1100, U6.5, , +1.5, Draw, , 
#> 4       PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 124, -188, -1050, 135, 195, -125, -1.5, U8.5, , Draw, , 
#> 5        MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -135, 310, -125, 110, 195, -148, , -1.5, U8.5, Draw, , 
#> 6      PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -1450, 1200, 120, 850, 4500, 3500, +2.5, , U5.5, Draw, , 
#> 7        MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 100, 154, -210, -130, 180, -500, , -1.5, U5.5, , Draw, 
#> 8     MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 2200, -180, 124, 3500, 19000, 1400, , +3.5, U7.5, Draw, , 
#> 9  OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 135, -298, -1150, 60000, -600, -3000, U12.5, -5.5, , Draw, , 
#> 10      MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -520, 150, 114, -210, 210, -2500, , U6.5, -1.5, , Draw, 
#> 11      PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -154, -110, 420, 3000, 240, 1800, +1.5, U4.5, , , Draw, 
#>    awayTeam.name.default
#> 1                  Blues
#> 2                 Bruins
#> 3                 Devils
#> 4                 Sabres
#> 5              Canadiens
#> 6            Maple Leafs
#> 7                   Jets
#> 8                 Flames
#> 9                  Kings
#> 10                Sharks
#> 11        Golden Knights
#> 
# }
```
