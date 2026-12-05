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
#> [1] "2026-12-05"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-05T19:00:38Z"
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
#> 1  2026020464        2 2026-12-05T18:00:00Z           6             BOS
#> 2  2026020465        2 2026-12-05T18:00:00Z           8             MTL
#> 3  2026020466        2 2026-12-05T19:00:00Z          18             NSH
#> 4  2026020467        2 2026-12-05T20:00:00Z           5             PIT
#> 5  2026020468        2 2026-12-05T20:30:00Z          20             CGY
#> 6  2026020469        2 2026-12-06T00:00:00Z           9             OTT
#> 7  2026020470        2 2026-12-06T00:00:00Z           3             NYR
#> 8  2026020471        2 2026-12-06T00:00:00Z          12             CAR
#> 9  2026020472        2 2026-12-06T00:00:00Z          54             VGK
#> 10 2026020473        2 2026-12-06T01:00:00Z          30             MIN
#> 11 2026020474        2 2026-12-06T03:00:00Z          26             LAK
#> 12 2026020475        2 2026-12-06T03:00:00Z          23             VAN
#>                                          homeTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#> 12 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#>                                                                                                                                                  homeTeam.odds
#> 1  PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -135, 300, 145, -200, -375, -625, -1.5, Draw, O7.5, , , 
#> 2    OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 100, -115, 240, 165, 215, -115, O6.5, , -1.5, , Draw, 
#> 3                                  OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, 114, 135, 200, -120, 275, O6.5, , -1.5, , Draw
#> 4                                 PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, -218, -118, 114, 165, 285, +1.5, O6.5, , , Draw
#> 5                                 MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, 295, -105, 136, -185, 195, Draw, O6.5, , +1.5, 
#> 6                                 MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, 265, 180, 120, -155, -102, Draw, -1.5, , , O5.5
#> 7                                  OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, 114, -205, 280, 124, 190, O6.5, +1.5, Draw, , 
#> 8                               MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 320, -150, -110, -115, -285, Draw, , O6.5, -1.5, 
#> 9                                 MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, 110, 285, -162, 154, -102, , Draw, , -1.5, O6.5
#> 10                               OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, -135, -110, -198, 130, 280, O5.5, , , -1.5, Draw
#> 11                                 MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, 150, -115, 100, 275, 210, , , O6.5, Draw, -1.5
#> 12                                  PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, 114, 102, 360, 295, 380, +1.5, O6.5, Draw, , 
#>    homeTeam.name.default homeTeam.name.fr awayTeam.id awayTeam.abbrev
#> 1                 Bruins             <NA>          17             DET
#> 2              Canadiens             <NA>          13             FLA
#> 3              Predators             <NA>          29             CBJ
#> 4               Penguins             <NA>           1             NJD
#> 5                 Flames             <NA>          15             WSH
#> 6               Senators        Sénateurs          14             TBL
#> 7                Rangers             <NA>          21             COL
#> 8             Hurricanes             <NA>          10             TOR
#> 9         Golden Knights             <NA>          52             WPG
#> 10                  Wild             <NA>           4             PHI
#> 11                 Kings             <NA>          68             UTA
#> 12               Canucks             <NA>          25             DAL
#>                                                    awayTeam.logo
#> 1            https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 2            https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 3            https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 4            https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 6            https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 7            https://assets.nhle.com/logos/nhl/svg/COL_light.svg
#> 8            https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 9            https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 10           https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 11           https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 12           https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#>                                                                                                                                                  awayTeam.odds
#> 1     PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 105, 300, -188, 550, 270, 400, +1.5, Draw, U7.5, , , 
#> 2  OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -130, -115, -330, 170, 215, -115, U6.5, , +1.5, , Draw, 
#> 3                                 OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, -135, 155, -245, 100, 275, U6.5, , +1.5, , Draw
#> 4                                 PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, 180, -102, -135, 125, 285, -1.5, U6.5, , , Draw
#> 5                                 MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, 295, -115, -162, 154, 105, Draw, U6.5, , -1.5, 
#> 6                                 MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, 265, -218, 180, 130, -118, Draw, +1.5, , , U5.5
#> 7                                 OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, -135, 170, 280, -148, 110, U6.5, -1.5, Draw, , 
#> 8                                 MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, 320, 310, -110, -105, 230, Draw, , U6.5, +1.5, 
#> 9                                 MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, 190, 285, 136, -185, -118, , Draw, , +1.5, U6.5
#> 10                                 OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, 114, 240, 164, -155, 280, U5.5, , , +1.5, Draw
#> 11                               MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, 140, -105, -120, 275, -258, , , U6.5, Draw, +1.5
#> 12                              PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, -135, -122, 360, -375, -190, -1.5, U6.5, Draw, , 
#>    awayTeam.name.default
#> 1              Red Wings
#> 2               Panthers
#> 3           Blue Jackets
#> 4                 Devils
#> 5               Capitals
#> 6              Lightning
#> 7              Avalanche
#> 8            Maple Leafs
#> 9                   Jets
#> 10                Flyers
#> 11               Mammoth
#> 12                 Stars
#> 
# }
```
