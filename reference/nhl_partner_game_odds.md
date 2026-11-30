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
#> [1] "2026-11-29"
#> 
#> $lastUpdatedUTC
#> [1] "2026-11-30T00:00:38Z"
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
#> 1 2026020428        2 2026-11-29T19:00:00Z          16             CHI
#> 2 2026020429        2 2026-11-29T22:00:00Z           6             BOS
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#>                                                                                                                                                 homeTeam.odds
#> 1   MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -720, 140, 390, -210, 145, 195, , Draw, , O5.5, -1.5, 
#> 2 PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -135, -1300, 100, 105, 155, -285, -1.5, , O6.5, , Draw, 
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1            Blackhawks          30             MIN
#> 2                Bruins          23             VAN
#>                                         awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#>                                                                                                                                               awayTeam.odds
#> 1 MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 450, 140, 125, 160, -188, -265, , Draw, , U5.5, +1.5, 
#> 2  PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 105, 700, -130, 400, 155, 210, +1.5, , U6.5, , Draw, 
#>   awayTeam.name.default
#> 1                  Wild
#> 2               Canucks
#> 
# }
```
