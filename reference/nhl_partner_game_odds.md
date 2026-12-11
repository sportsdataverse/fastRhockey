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
#> [1] "2026-12-10"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-11T04:00:38Z"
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
#> 1  2026020499        2 2026-12-11T00:00:00Z           7             BUF
#> 2  2026020500        2 2026-12-11T00:00:00Z           8             MTL
#> 3  2026020501        2 2026-12-11T00:00:00Z           9             OTT
#> 4  2026020502        2 2026-12-11T00:00:00Z          14             TBL
#> 5  2026020503        2 2026-12-11T00:00:00Z          13             FLA
#> 6  2026020504        2 2026-12-11T00:00:00Z           2             NYI
#> 7  2026020505        2 2026-12-11T00:00:00Z          29             CBJ
#> 8  2026020506        2 2026-12-11T00:00:00Z          52             WPG
#> 9  2026020507        2 2026-12-11T02:00:00Z          68             UTA
#> 10 2026020508        2 2026-12-11T02:00:00Z          23             VAN
#> 11 2026020509        2 2026-12-11T02:30:00Z          55             SEA
#>                                          homeTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/BUF_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/FLA_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/NYI_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/WPG_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/VAN_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#>                                                                                                                                                      homeTeam.odds
#> 1      MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 2200, 105, 2200, 500, -110, 1500, , +2.5, , Draw, O4.5, 
#> 2      MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 650, -450, -135, 1300, 550, -168, , Draw, , -1.5, O7.5, 
#> 3      MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 230, -425, 154, -190, 100, -1025, Draw, , O7.5, , -1.5, 
#> 4      MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 8000, 1100, 850, -160, 160, 5000, , , Draw, +2.5, O5.5, 
#> 5       MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -145, 600, -200, 210, 340, -162, , -1.5, Draw, O1.5, , 
#> 6       MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 400, 105, -160, 390, 1700, 1200, Draw, O4.5, +1.5, , , 
#> 7    MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 220, 124, -520, -135, -230, -3500, Draw, -1.5, , O10.5, , 
#> 8        OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 110, 215, 350, 105, -135, -135, O6.5, , -1.5, Draw, , 
#> 9      PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 105, -110, 225, -175, -920, -775, -1.5, O4.5, Draw, , , 
#> 10 PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -154, 8000, 60000, 40000, -125, 2500, +5.5, , , Draw, O6.5, 
#> 11   PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -180, 140, 50000, 20000, 2200, 425, +4.5, O9.5, , Draw, , 
#>    homeTeam.name.default homeTeam.name.fr awayTeam.id awayTeam.abbrev
#> 1                 Sabres             <NA>          22             EDM
#> 2              Canadiens             <NA>          24             ANA
#> 3               Senators        Sénateurs          54             VGK
#> 4              Lightning             <NA>           6             BOS
#> 5               Panthers             <NA>           5             PIT
#> 6              Islanders             <NA>          20             CGY
#> 7           Blue Jackets             <NA>          30             MIN
#> 8                   Jets             <NA>          16             CHI
#> 9                Mammoth             <NA>          19             STL
#> 10               Canucks             <NA>          18             NSH
#> 11                Kraken             <NA>          15             WSH
#>                                                    awayTeam.logo
#> 1            https://assets.nhle.com/logos/nhl/svg/EDM_light.svg
#> 2            https://assets.nhle.com/logos/nhl/svg/ANA_light.svg
#> 3            https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#> 4            https://assets.nhle.com/logos/nhl/svg/BOS_light.svg
#> 5            https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 6            https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 7            https://assets.nhle.com/logos/nhl/svg/MIN_light.svg
#> 8            https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 9            https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 10           https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/WSH_secondary_light.svg
#>                                                                                                                                                         awayTeam.odds
#> 1     MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -10000, -135, -500, 500, -120, -4500, , -2.5, , Draw, U4.5, 
#> 2         MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 950, -450, 105, -3200, -920, 130, , Draw, , +1.5, U7.5, 
#> 3           MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 230, 300, -200, 900, -130, 575, Draw, , U7.5, , +1.5, 
#> 4     MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -1100, -2500, 850, 124, -210, -2e+05, , , Draw, -2.5, U5.5, 
#> 5         MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 114, -1050, -200, -280, 500, 126, , +1.5, Draw, U1.5, , 
#> 6        MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 400, -135, 124, -600, -380, -3000, Draw, U4.5, -1.5, , , 
#> 7         MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 220, -160, 350, 105, 2200, 1300, Draw, +1.5, , U10.5, , 
#> 8           OVER_UNDER, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -140, 275, -520, 105, 105, 105, U6.5, , +1.5, Draw, , 
#> 9           PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, -135, -120, 225, 750, 550, 475, +1.5, U4.5, Draw, , , 
#> 10 PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, 120, -1e+05, -8000, 40000, -105, -20000, -5.5, , , Draw, U6.5, 
#> 11   PUCK_LINE, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_2_WAY_TNB, 140, -180, -2500, 20000, -10000, -675, -4.5, U9.5, , Draw, , 
#>    awayTeam.name.default
#> 1                 Oilers
#> 2                  Ducks
#> 3         Golden Knights
#> 4                 Bruins
#> 5               Penguins
#> 6                 Flames
#> 7                   Wild
#> 8             Blackhawks
#> 9                  Blues
#> 10             Predators
#> 11              Capitals
#> 
# }
```
