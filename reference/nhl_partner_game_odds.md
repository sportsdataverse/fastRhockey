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
#> [1] "2026-12-11"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-11T19:30:37Z"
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
#> 1 2026020510        2 2026-12-12T00:00:00Z          17             DET
#> 2 2026020511        2 2026-12-12T00:00:00Z           4             PHI
#> 3 2026020512        2 2026-12-12T00:00:00Z          12             CAR
#> 4 2026020513        2 2026-12-12T03:00:00Z          28             SJS
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#>                                                                                                                    homeTeam.odds
#> 1    OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, 114, -122, 205, 130, 285, O6.5, , -1.5, , Draw
#> 2  PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, 124, -205, -130, -130, 285, -1.5, , , O5.5, Draw
#> 3 MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, -250, -102, 400, -155, -395, , O6.5, Draw, -1.5, 
#> 4   MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, 114, 280, -225, 165, -105, , Draw, +1.5, , O6.5
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1             Red Wings           3             NYR
#> 2                Flyers          20             CGY
#> 3            Hurricanes           2             NYI
#> 4                Sharks          26             LAK
#>                                         awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#>                                                                                                                  awayTeam.odds
#> 1 OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, -135, 102, -250, 155, 285, U6.5, , +1.5, , Draw
#> 2  PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, -148, 170, 280, 110, 285, +1.5, , , U5.5, Draw
#> 3  MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, 500, -118, 400, 130, 310, , U6.5, Draw, +1.5, 
#> 4 MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, -135, 280, 185, 130, -115, , Draw, -1.5, , U6.5
#>   awayTeam.name.default
#> 1               Rangers
#> 2                Flames
#> 3             Islanders
#> 4                 Kings
#> 
# }
```
