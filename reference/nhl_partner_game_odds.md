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
#> [1] "2026-12-30"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-31T04:30:37Z"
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
#> 1 2026020637        2 2026-12-30T21:00:00Z           2             NYI
#> 2 2026020638        2 2026-12-31T00:00:00Z          13             FLA
#> 3 2026020639        2 2026-12-31T00:30:00Z           6             BOS
#> 4 2026020640        2 2026-12-31T02:30:00Z          23             VAN
#> 5 2026020641        2 2026-12-31T03:00:00Z          26             LAK
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#>                                                                                                                                                  homeTeam.odds
#> 1   MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 750, 170, 8000, 400, -125, 5000, , O6.5, , Draw, +1.5, 
#> 2    MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 145, 140, 240, -145, 650, -188, , Draw, O7.5, , -1.5, 
#> 3   MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 325, -245, -145, 215, 1300, 800, , O4.5, +1.5, Draw, , 
#> 4   MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -140, 135, 190, -280, 154, -550, , -1.5, Draw, , O5.5, 
#> 5 PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -145, -1450, 380, 1100, -188, 800, +2.5, , Draw, , O4.5, 
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1             Islanders          15             WSH
#> 2              Panthers           7             BUF
#> 3                Bruins          22             EDM
#> 4               Canucks          55             SEA
#> 5                 Kings          10             TOR
#>                                                   awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 2           https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 3           https://assets.nhle.com/logos/nhl/svg/EDM_light.svg
#> 4           https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#> 5           https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#>                                                                                                                                                     awayTeam.odds
#> 1 MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -1450, -220, -500, 400, -105, -2e+05, , U6.5, , Draw, -1.5, 
#> 2      MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 300, 140, -330, 114, -1150, 145, , Draw, U7.5, , +1.5, 
#> 3     MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -475, 185, 114, 215, -200, -1600, , U4.5, -1.5, Draw, , 
#> 4       MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 600, -175, 190, 210, -200, 360, , +1.5, Draw, , U5.5, 
#> 5      PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 114, 750, 380, -320, 145, -1600, -2.5, , Draw, , U4.5, 
#>   awayTeam.name.default
#> 1              Capitals
#> 2                Sabres
#> 3                Oilers
#> 4                Kraken
#> 5           Maple Leafs
#> 
# }
```
