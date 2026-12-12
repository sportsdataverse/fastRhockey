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
#> [1] "2026-12-12T04:30:37Z"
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
#>                                                                                                                                                     homeTeam.odds
#> 1       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -110, 400, -175, 600, 190, 350, O8.5, , +1.5, , Draw, 
#> 2 PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 220, -20000, -4000, 124, 2200, -2200, -4.5, , , O4.5, Draw, 
#> 3      MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 235, 175, -175, 380, -210, -285, , O5.5, Draw, -1.5, , 
#> 4       MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 100, 195, -315, 200, -120, 105, , Draw, +1.5, , O5.5, 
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
#>                                                                                                                                                    awayTeam.odds
#> 1    OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -120, -620, 135, -135, 190, -525, U8.5, , -1.5, , Draw, 
#> 2 PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -298, 3000, 13000, -160, 2200, 1000, +4.5, , , U4.5, Draw, 
#> 3     MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 700, -230, -175, -580, 160, 210, , U5.5, Draw, +1.5, , 
#> 4     MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -130, 195, 230, 150, -110, -135, , Draw, -1.5, , U5.5, 
#>   awayTeam.name.default
#> 1               Rangers
#> 2                Flames
#> 3             Islanders
#> 4                 Kings
#> 
# }
```
