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
#> [1] "2026-11-30"
#> 
#> $lastUpdatedUTC
#> [1] "2026-11-30T20:00:38Z"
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
#> 1 2026020430        2 2026-11-30T18:00:00Z          18             NSH
#> 2 2026020431        2 2026-12-01T00:00:00Z           3             NYR
#> 3 2026020432        2 2026-12-01T00:00:00Z           5             PIT
#> 4 2026020433        2 2026-12-01T00:30:00Z          10             TOR
#> 5 2026020434        2 2026-12-01T00:30:00Z          52             WPG
#> 6 2026020435        2 2026-12-01T02:30:00Z          68             UTA
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 6 https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#>                                                                                                                                               homeTeam.odds
#> 1 MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 105, -2500, 500, 130, 265, 120, , +1.5, O5.5, Draw, , 
#> 2                               PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, -148, 250, 110, 300, 170, +1.5, , O6.5, Draw, 
#> 3                               OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, 105, 140, -115, 285, 210, O6.5, , , Draw, -1.5
#> 4                               MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, 125, -135, 285, 185, 110, , , Draw, -1.5, O6.5
#> 5                             MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, -285, -118, 320, 110, -155, , -1.5, Draw, O6.5, 
#> 6                              MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, 285, -258, -112, 145, 100, Draw, +1.5, O6.5, , 
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1             Predators           9             OTT
#> 2               Rangers          12             CAR
#> 3              Penguins          29             CBJ
#> 4           Maple Leafs           4             PHI
#> 5                  Jets          16             CHI
#> 6               Mammoth           8             MTL
#>                                         awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 6 https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#>                                                                                                                                                 awayTeam.odds
#> 1 MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -135, 1100, -810, 130, 175, -154, , -1.5, U5.5, Draw, , 
#> 2                               PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, 124, -120, -130, 300, -205, -1.5, , U6.5, Draw, 
#> 3                               OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -125, 145, -105, 285, -258, U6.5, , , Draw, +1.5
#> 4                                MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, 165, 114, 285, -225, -130, , , Draw, +1.5, U6.5
#> 5                                MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, 230, -102, 320, -130, 330, , +1.5, Draw, U6.5, 
#> 6                                MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, 285, 210, -108, 140, -120, Draw, -1.5, U6.5, , 
#>   awayTeam.name.default awayTeam.name.fr
#> 1              Senators        Sénateurs
#> 2            Hurricanes             <NA>
#> 3          Blue Jackets             <NA>
#> 4                Flyers             <NA>
#> 5            Blackhawks             <NA>
#> 6             Canadiens             <NA>
#> 
# }
```
