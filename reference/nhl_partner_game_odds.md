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
#> [1] "2026-12-29"
#> 
#> $lastUpdatedUTC
#> [1] "2026-12-30T05:00:38Z"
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
#> 1  2026020626        2 2026-12-30T00:00:00Z           8             MTL
#> 2  2026020627        2 2026-12-30T00:00:00Z           9             OTT
#> 3  2026020628        2 2026-12-30T00:00:00Z          14             TBL
#> 4  2026020629        2 2026-12-30T00:00:00Z           3             NYR
#> 5  2026020630        2 2026-12-30T00:00:00Z           5             PIT
#> 6  2026020631        2 2026-12-30T01:00:00Z          16             CHI
#> 7  2026020632        2 2026-12-30T01:00:00Z          20             CGY
#> 8  2026020633        2 2026-12-30T02:00:00Z          21             COL
#> 9  2026020634        2 2026-12-30T02:00:00Z          68             UTA
#> 10 2026020635        2 2026-12-30T02:40:00Z          55             SEA
#> 11 2026020636        2 2026-12-30T03:00:00Z          24             ANA
#>                                          homeTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/MTL_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/OTT_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/TBL_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/NYR_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/PIT_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/CHI_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/CGY_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/COL_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/UTA_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/SEA_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/ANA_light.svg
#>                                                                                                                                                        homeTeam.odds
#> 1         MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 2200, 650, 120, -135, 500, 1600, , , O6.5, +2.5, Draw, 
#> 2  PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 120, -15000, -166, 2200, -3500, -2e+05, -3.5, , O6.5, Draw, , 
#> 3     PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -120, -1300, 600, -600, -110, -5000, -2.5, , Draw, , O8.5, 
#> 4    MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -700, -1600, 650, 105, -130, -10000, , , Draw, O10.5, -2.5, 
#> 5         OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -166, 130, 140, 290, -298, 140, O10.5, , Draw, , +1.5, 
#> 6          MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 1100, 185, 325, -115, 235, 700, , O5.5, , +1.5, Draw, 
#> 7    MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -20000, 310, -105, -520, 30000, -975, , -4.5, O6.5, , Draw, 
#> 8         MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -210, 340, 520, -154, 210, -168, Draw, , -1.5, , O7.5, 
#> 9         OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 220, -8500, -125, 200, 650, 400, O7.5, , -2.5, Draw, , 
#> 10   MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -10000, -425, -315, -125, 450, -3000, , , O2.5, -2.5, Draw, 
#> 11       MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 2000, 500, -105, 650, -125, 1500, , Draw, O8.5, , +2.5, 
#>    homeTeam.name.default homeTeam.name.fr awayTeam.id awayTeam.abbrev
#> 1              Canadiens             <NA>          29             CBJ
#> 2               Senators        Sénateurs          25             DAL
#> 3              Lightning             <NA>          18             NSH
#> 4                Rangers             <NA>          17             DET
#> 5               Penguins             <NA>          12             CAR
#> 6             Blackhawks             <NA>          54             VGK
#> 7                 Flames             <NA>          28             SJS
#> 8              Avalanche             <NA>          19             STL
#> 9                Mammoth             <NA>           1             NJD
#> 10                Kraken             <NA>           4             PHI
#> 11                 Ducks             <NA>          10             TOR
#>                                          awayTeam.logo
#> 1  https://assets.nhle.com/logos/nhl/svg/CBJ_light.svg
#> 2  https://assets.nhle.com/logos/nhl/svg/DAL_light.svg
#> 3  https://assets.nhle.com/logos/nhl/svg/NSH_light.svg
#> 4  https://assets.nhle.com/logos/nhl/svg/DET_light.svg
#> 5  https://assets.nhle.com/logos/nhl/svg/CAR_light.svg
#> 6  https://assets.nhle.com/logos/nhl/svg/VGK_light.svg
#> 7  https://assets.nhle.com/logos/nhl/svg/SJS_light.svg
#> 8  https://assets.nhle.com/logos/nhl/svg/STL_light.svg
#> 9  https://assets.nhle.com/logos/nhl/svg/NJD_light.svg
#> 10 https://assets.nhle.com/logos/nhl/svg/PHI_light.svg
#> 11 https://assets.nhle.com/logos/nhl/svg/TOR_light.svg
#>                                                                                                                                                     awayTeam.odds
#> 1   MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -525, -1150, -154, 105, 500, -5000, , , U6.5, -2.5, Draw, 
#> 2    PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -154, 2500, 130, 2200, 9000, 5000, +3.5, , U6.5, Draw, , 
#> 3     PUCK_LINE, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -110, 700, 600, 2200, -120, 1600, +2.5, , Draw, , U8.5, 
#> 4     MONEY_LINE_3_WAY, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 2800, 800, 650, -135, 100, 2000, , , Draw, U10.5, +2.5, 
#> 5      OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, 130, -166, 140, 150, 220, -182, U10.5, , Draw, , -1.5, 
#> 6   MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -210, -245, -475, -115, 235, -1300, , U5.5, , -1.5, Draw, 
#> 7   MONEY_LINE_3_WAY, PUCK_LINE, OVER_UNDER, MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 60000, -445, -125, 350, 30000, 550, , +4.5, U6.5, , Draw, 
#> 8      MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, PUCK_LINE, MONEY_LINE_2_WAY, OVER_UNDER, MONEY_LINE_2_WAY_TNB, -210, 550, -850, 120, -280, 130, Draw, , +1.5, , U7.5, 
#> 9    OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, -298, 2000, -105, 200, -150, -625, U7.5, , +2.5, Draw, , 
#> 10    MONEY_LINE_2_WAY, MONEY_LINE_3_WAY, OVER_UNDER, PUCK_LINE, MONEY_LINE_3_WAY, MONEY_LINE_2_WAY_TNB, 2200, 1700, 230, -105, 450, 1200, , , U2.5, +2.5, Draw, 
#> 11 MONEY_LINE_3_WAY, MONEY_LINE_3_WAY, OVER_UNDER, MONEY_LINE_2_WAY, PUCK_LINE, MONEY_LINE_2_WAY_TNB, -500, 500, -125, -1150, -105, -4500, , Draw, U8.5, , -2.5, 
#>    awayTeam.name.default
#> 1           Blue Jackets
#> 2                  Stars
#> 3              Predators
#> 4              Red Wings
#> 5             Hurricanes
#> 6         Golden Knights
#> 7                 Sharks
#> 8                  Blues
#> 9                 Devils
#> 10                Flyers
#> 11           Maple Leafs
#> 
# }
```
