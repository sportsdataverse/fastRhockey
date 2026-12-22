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
#> [1] "2026-12-21"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-22T03:30:37Z"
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
#>       gameId gameType         startTimeUTC homeTeam.id homeTeam.abbrev
#> 1 2026020585        2 2026-12-21T19:00:00Z          10             TOR
#> 2 2026020586        2 2026-12-22T00:00:00Z          13             FLA
#> 3 2026020587        2 2026-12-22T00:00:00Z           4             PHI
#> 4 2026020588        2 2026-12-22T02:00:00Z          23             VAN
#> 5 2026020589        2 2026-12-22T03:00:00Z          54             VGK
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#>                                                                                                                                                   homeTeam.odds
#> 1   OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -166, 5000, 1000, 750, 105, 3000, O3.5, , , Draw, +2.5, 
#> 2    MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 140, 135, -154, 520, 185, -218, Draw, , , -1.5, O11.5, 
#> 3   OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 135, -125, 100, -575, 550, -7000, O6.5, , -2.5, , Draw, 
#> 4   MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -180, -105, 280, 145, -298, -575, , -1.5, Draw, O5.5, , 
#> 5 MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 550, -130, -140, -425, -750, -1600, Draw, O7.5, -2.5, , , 
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1           Maple Leafs          15             WSH
#> 2              Panthers          19             STL
#> 3                Flyers          29             CBJ
#> 4               Canucks          68             UTA
#> 5        Golden Knights          12             CAR
#>                                                   awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 2           https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 3           https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 4           https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 5           https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#>                                                                                                                                                    awayTeam.odds
#> 1 OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 130, -900, -2100, 750, -135, -50000, U3.5, , , Draw, -2.5, 
#> 2     MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 140, 340, 120, -850, -245, 165, Draw, , , +1.5, U11.5, 
#> 3   OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -175, -105, -130, 2500, 550, 1800, U6.5, , +2.5, , Draw, 
#> 4      MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 550, -125, 280, -188, 220, 375, , +1.5, Draw, U5.5, , 
#> 5       MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 550, 100, 110, 1100, 470, 800, Draw, U7.5, +2.5, , , 
#>   awayTeam.name.default
#> 1              Capitals
#> 2                 Blues
#> 3          Blue Jackets
#> 4               Mammoth
#> 5            Hurricanes
#> 
# }
```
