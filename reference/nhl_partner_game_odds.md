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
#> [1] "2026-12-27"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-27T19:00:38Z"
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
#> 1 2026020612        2 2026-12-27T20:00:00Z          16             CHI
#> 2 2026020613        2 2026-12-27T23:00:00Z          29             CBJ
#> 3 2026020614        2 2026-12-27T22:00:00Z          19             STL
#> 4 2026020615        2 2026-12-28T00:00:00Z           8             MTL
#> 5 2026020616        2 2026-12-28T00:00:00Z           1             NJD
#> 6 2026020617        2 2026-12-28T00:00:00Z           2             NYI
#> 7 2026020618        2 2026-12-28T01:00:00Z          24             ANA
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 6 https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 7 https://assets.nhle.com/logos/nhl/svg/ANA_light.svg
#>                                                                                                                   homeTeam.odds
#> 1  PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, -218, 190, 120, -130, 275, +1.5, , , O5.5, Draw
#> 2   OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, 114, -180, 205, 150, 285, O6.5, +1.5, , , Draw
#> 3  OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, -102, 125, 280, -135, 185, O6.5, , Draw, , -1.5
#> 4  MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, 260, -102, 155, 110, -270, Draw, , , O5.5, +1.5
#> 5 MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -110, -130, -198, 300, 124, , O6.5, , Draw, -1.5
#> 6  OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, -118, -170, 285, 210, 164, O5.5, +1.5, Draw, , 
#> 7  OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, -130, 220, 145, 310, -162, O6.5, , , Draw, +1.5
#>   homeTeam.name.default awayTeam.id awayTeam.abbrev
#> 1            Blackhawks           4             PHI
#> 2          Blue Jackets          22             EDM
#> 3                 Blues           3             NYR
#> 4             Canadiens          25             DAL
#> 5                Devils           6             BOS
#> 6             Islanders           9             OTT
#> 7                 Ducks          21             COL
#>                                         awayTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/EDM_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 6 https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 7 https://assets.nhle.com/logos/nhl/svg/COL_light.svg
#>                                                                                                                  awayTeam.odds
#> 1  PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, 180, 115, -142, 110, 275, -1.5, , , U5.5, Draw
#> 2 OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, -135, 150, 105, -180, 285, U6.5, -1.5, , , Draw
#> 3 OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, -118, 165, 280, 114, -225, U6.5, , Draw, , +1.5
#> 4 MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, 260, -118, 145, -130, 220, Draw, , , U5.5, -1.5
#> 5  MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, 225, 110, 164, 300, -148, , U6.5, , Draw, +1.5
#> 6 OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, -102, 142, 285, 100, -198, U5.5, -1.5, Draw, , 
#> 7 OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, 110, -110, -175, 310, 136, U6.5, , , Draw, -1.5
#>   awayTeam.name.default awayTeam.name.fr
#> 1                Flyers             <NA>
#> 2                Oilers             <NA>
#> 3               Rangers             <NA>
#> 4                 Stars             <NA>
#> 5                Bruins             <NA>
#> 6              Senators        Sénateurs
#> 7             Avalanche             <NA>
#> 
# }
```
