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
#> [1] "2026-12-31"
#> 
#> $lastUpdatedUTC
#> [1] "2027-01-01T02:00:38Z"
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
#> 1 2026020642        2 2026-12-31T19:00:00Z           9             OTT
#> 2 2026020643        2 2026-12-31T19:00:00Z          17             DET
#> 3 2026020644        2 2026-12-31T19:00:00Z          14             TBL
#> 4 2026020645        2 2026-12-31T19:00:00Z          29             CBJ
#> 5 2026020646        2 2026-12-31T20:00:00Z          54             VGK
#> 6 2026020647        2 2026-12-31T23:00:00Z          68             UTA
#> 7 2026020648        2 2027-01-01T01:00:00Z          20             CGY
#> 8 2026020649        2 2027-01-01T02:00:00Z          25             DAL
#>                                         homeTeam.logo
#> 1 https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 2 https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 3 https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 5 https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#> 6 https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 7 https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 8 https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#>                                                                                                                                                       homeTeam.odds
#> 1 PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 130, -130, 30000, -3200, -1400, -20000, -5.5, O6.5, Draw, , , 
#> 2         MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 1200, -160, 295, 650, 100, 850, , O8.5, Draw, , +1.5, 
#> 3       MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 500, -160, -345, 2200, 650, 1600, Draw, +3.5, O5.5, , , 
#> 4      PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 520, 8000, 165, 7000, 1400, 4000, +4.5, , O11.5, , Draw, 
#> 5        MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 3500, 100, -160, 235, 400, 2000, , O6.5, +1.5, Draw, , 
#> 6        OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 165, 100, -8500, 225, 1100, 650, O3.5, , +1.5, Draw, , 
#> 7      MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 340, -110, -215, -145, -395, -625, Draw, O6.5, , -1.5, , 
#> 8                                       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, 110, -155, 164, 115, 280, O6.5, , -1.5, , Draw
#>   homeTeam.name.default homeTeam.name.fr awayTeam.id awayTeam.abbrev
#> 1              Senators        Sénateurs           5             PIT
#> 2             Red Wings             <NA>          12             CAR
#> 3             Lightning             <NA>           8             MTL
#> 4          Blue Jackets             <NA>          15             WSH
#> 5        Golden Knights             <NA>          19             STL
#> 6               Mammoth             <NA>          21             COL
#> 7                Flames             <NA>          52             WPG
#> 8                 Stars             <NA>           3             NYR
#>                                                   awayTeam.logo
#> 1           https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 2           https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 3           https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 4 https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 5           https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 6           https://assets.nhle.com/logos/nhl/svg/COL_light.svg
#> 7           https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 8           https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#>                                                                                                                                                        awayTeam.odds
#> 1     PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -166, 100, 30000, 1300, 35000, 2500, +5.5, U6.5, Draw, , , 
#> 2      MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -265, 124, 295, -1150, -130, -1750, , U8.5, Draw, , -1.5, 
#> 3       MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 500, 124, 250, -550, -1150, -5000, Draw, -3.5, U5.5, , , 
#> 4 PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -850, -4800, -215, -1800, 1400, -1e+05, -4.5, , U11.5, , Draw, 
#> 5      MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -265, -130, 124, 235, -620, -10000, , U6.5, -1.5, Draw, , 
#> 6      OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -215, -130, 2000, 225, -200, -1200, U3.5, , -1.5, Draw, , 
#> 7           MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 340, -120, 550, 114, 280, 400, Draw, U6.5, , +1.5, , 
#> 8                                       OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, -130, 130, -198, 180, 280, U6.5, , +1.5, , Draw
#>   awayTeam.name.default
#> 1              Penguins
#> 2            Hurricanes
#> 3             Canadiens
#> 4              Capitals
#> 5                 Blues
#> 6             Avalanche
#> 7                  Jets
#> 8               Rangers
#> 
# }
```
