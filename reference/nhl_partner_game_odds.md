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
#> [1] "2026-12-04"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-05T04:30:38Z"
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
#> 1 2026020460        2 2026-12-05T00:00:00Z           2             NYI
#> 2 2026020461        2 2026-12-05T01:00:00Z          19             STL
#> 3 2026020462        2 2026-12-05T02:00:00Z          23             VAN
#> 4 2026020463        2 2026-12-05T03:00:00Z          24             ANA
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/ANA_light.svg
#>                                                                                                                                                       homeTeam.odds
#> 1        MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 450, 124, 1500, -188, 425, 1100, , O6.5, , +1.5, Draw, 
#> 2 PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -180, 1000, -3500, -1200, -175, -1e+05, -2.5, Draw, , , O3.5, 
#> 3      PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -125, -105, 4500, 300, 575, 2500, +1.5, O10.5, , Draw, , 
#> 4    OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 114, 600, -1150, -166, -550, -3000, O11.5, Draw, , -2.5, , 
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1             Islanders          28             SJS
#> 2                 Blues          16             CHI
#> 3               Canucks           7             BUF
#> 4                 Ducks          55             SEA
#>                                         awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#>                                                                                                                                                     awayTeam.odds
#> 1    MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -720, -160, -390, 145, 425, -2500, , U6.5, , -1.5, Draw, 
#> 2     PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 140, 1000, 1400, 6000, 135, 4000, +2.5, Draw, , , U3.5, 
#> 3 PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -105, -125, -350, 300, -950, -20000, -1.5, U10.5, , Draw, , 
#> 4     OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -145, 600, 650, 130, 1700, 1200, U11.5, Draw, , +2.5, , 
#>   awayTeam.name.default
#> 1                Sharks
#> 2            Blackhawks
#> 3                Sabres
#> 4                Kraken
#> 
# }
```
