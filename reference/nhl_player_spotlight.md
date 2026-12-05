# **NHL Player Spotlight**

Returns the current NHL player spotlight - featured players highlighted
by the league.

## Usage

``` r
nhl_player_spotlight()
```

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                |           |                                          |
|----------------|-----------|------------------------------------------|
| col_name       | types     | description                              |
| player_id      | integer   | Unique player identifier.                |
| player_slug    | character | URL slug for the player.                 |
| position       | character | Player position.                         |
| sweater_number | integer   | Player sweater (jersey) number.          |
| team_id        | integer   | Unique team identifier.                  |
| headshot       | character | URL of the player headshot image.        |
| team_tri_code  | character | Three-letter team code.                  |
| team_logo      | character | URL of the team logo image.              |
| sort_id        | integer   | Sort order identifier for the spotlight. |
| name_default   | character | Player name (default localization).      |
| name_cs        | character | Player name (Czech localization).        |
| name_fi        | character | Player name (Finnish localization).      |
| name_sk        | character | Player name (Slovak localization).       |

## Examples

``` r
# \donttest{
  try(nhl_player_spotlight())
#> ── NHL Player Spotlight ─────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-05 04:52:11 UTC
#> # A tibble: 10 × 10
#>    player_id player_slug  position sweater_number team_id headshot team_tri_code
#>        <int> <chr>        <chr>             <int>   <int> <chr>    <chr>        
#>  1   8477934 leon-draisa… C                    29      22 https:/… EDM          
#>  2   8482762 simon-edvin… D                    77      17 https:/… DET          
#>  3   8483445 cutter-gaut… L                    61      24 https:/… ANA          
#>  4   8483457 lane-hutson… D                    48       8 https:/… MTL          
#>  5   8482109 alexis-lafr… L                    13       3 https:/… NYR          
#>  6   8480069 cale-makar-… D                     8      21 https:/… COL          
#>  7   8479318 auston-matt… C                    34      10 https:/… TOR          
#>  8   8478402 connor-mcda… C                    97      22 https:/… EDM          
#>  9   8485366 matthew-sch… D                    48       2 https:/… NYI          
#> 10   8482661 jesper-wall… G                    30      30 https:/… MIN          
#> # ℹ 3 more variables: team_logo <chr>, sort_id <int>, name_default <chr>
# }
```
