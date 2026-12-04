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
#> [1] "2026-12-03"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-04T02:30:38Z"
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
#> 1  2026020448        2 2026-12-04T00:00:00Z          10             TOR
#> 2  2026020449        2 2026-12-04T00:00:00Z           9             OTT
#> 3  2026020450        2 2026-12-04T00:00:00Z          17             DET
#> 4  2026020451        2 2026-12-04T00:00:00Z           3             NYR
#> 5  2026020452        2 2026-12-04T00:30:00Z           4             PHI
#> 6  2026020453        2 2026-12-04T00:00:00Z          12             CAR
#> 7  2026020454        2 2026-12-04T01:00:00Z          18             NSH
#> 8  2026020455        2 2026-12-04T01:00:00Z          20             CGY
#> 9  2026020456        2 2026-12-04T01:00:00Z          22             EDM
#> 10 2026020457        2 2026-12-04T03:00:00Z          55             SEA
#> 11 2026020458        2 2026-12-04T03:00:00Z          54             VGK
#> 12 2026020459        2 2026-12-04T03:00:00Z          26             LAK
#>                                          homeTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/EDM_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#> 12 https://assets.nhle.com/logos/nhl/svg/LAK_light.svg
#>                                                                                                                                                         homeTeam.odds
#> 1            PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -125, 114, 900, 230, 700, 475, +1.5, O5.5, , Draw, , 
#> 2        OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -154, 9000, -180, 2000, 1900, 750, O6.5, , +3.5, , Draw, 
#> 3       OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 124, 40000, 2200, -270, 11000, 325, O5.5, , , +4.5, Draw, 
#> 4  MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -1600, -166, 240, -3500, 18000, -80000, , O13.5, -7.5, , Draw, 
#> 5         PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -540, 125, -130, 215, -120, -120, +1.5, Draw, O6.5, , , 
#> 6          OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 100, -260, 325, 2500, 205, 1400, O6.5, +1.5, , , Draw, 
#> 7     PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 145, -1050, 11000, -525, -115, -2500, -5.5, , Draw, , O7.5, 
#> 8           PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -105, -154, 270, 300, 800, 525, +1.5, O3.5, Draw, , , 
#> 9         MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 225, -145, 120, -280, -154, -475, Draw, , -1.5, , O3.5, 
#> 10                                        MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, 250, 114, 310, -142, 195, , O6.5, Draw, +1.5, 
#> 11                                      MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, -185, 136, -105, 290, -108, , -1.5, , Draw, O6.5
#> 12                                       PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, -205, 275, 205, -135, 124, +1.5, Draw, , O5.5, 
#>    homeTeam.name.default homeTeam.name.fr awayTeam.id awayTeam.abbrev
#> 1            Maple Leafs             <NA>          13             FLA
#> 2               Senators        Sénateurs           1             NJD
#> 3              Red Wings             <NA>          21             COL
#> 4                Rangers             <NA>          28             SJS
#> 5                 Flyers             <NA>           2             NYI
#> 6             Hurricanes             <NA>          29             CBJ
#> 7              Predators             <NA>          16             CHI
#> 8                 Flames             <NA>           7             BUF
#> 9                 Oilers             <NA>          15             WSH
#> 10                Kraken             <NA>          25             DAL
#> 11        Golden Knights             <NA>          68             UTA
#> 12                 Kings             <NA>          30             MIN
#>                                                    awayTeam.logo
#> 1            https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 2            https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 3            https://assets.nhle.com/logos/nhl/svg/COL_light.svg
#> 4            https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#> 5            https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 6            https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 7            https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 8            https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#> 10           https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#> 11           https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 12           https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#>                                                                                                                                                       awayTeam.odds
#> 1     PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -105, -145, -1850, 230, -175, -775, -1.5, U5.5, , Draw, , 
#> 2    OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 120, -3000, 140, -8500, 1900, -1450, U6.5, , -3.5, , Draw, 
#> 3  OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -160, -3000, -10000, 200, 11000, -475, U5.5, , , -4.5, Draw, 
#> 4    MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 4500, 130, -330, 1400, 18000, 3500, , U13.5, +7.5, , Draw, 
#> 5         PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 360, 125, 100, 225, -110, -110, -1.5, Draw, U6.5, , , 
#> 6      OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -130, 195, -475, -220, 205, -4000, U6.5, -1.5, , , Draw, 
#> 7    PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -188, 600, 11000, 40000, -115, 1100, +5.5, , Draw, , U7.5, 
#> 8       PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -125, 120, 270, -425, -210, -925, -1.5, U3.5, Draw, , , 
#> 9          MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 225, 500, -154, 210, 120, 325, Draw, , +1.5, , U3.5, 
#> 10                                    MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, -125, -135, 310, 120, -238, , U6.5, Draw, -1.5, 
#> 11                                     MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, 154, -162, 225, 290, -112, , +1.5, , Draw, U6.5
#> 12                                      PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, 170, 275, 105, 114, -148, -1.5, Draw, , U5.5, 
#>    awayTeam.name.default
#> 1               Panthers
#> 2                 Devils
#> 3              Avalanche
#> 4                 Sharks
#> 5              Islanders
#> 6           Blue Jackets
#> 7             Blackhawks
#> 8                 Sabres
#> 9               Capitals
#> 10                 Stars
#> 11               Mammoth
#> 12                  Wild
#> 
# }
```
