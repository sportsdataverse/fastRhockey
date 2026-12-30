# **Get ESPN NHL Transactions**

**Get ESPN NHL Transactions**

## Usage

``` r
espn_nhl_transactions(...)
```

## Arguments

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per transaction:

|                   |           |                              |
|-------------------|-----------|------------------------------|
| col_name          | types     | description                  |
| date              | character | Transaction date (ISO 8601). |
| description       | character | Transaction description.     |
| team_id           | character | ESPN team identifier.        |
| team_location     | character | Team city/location.          |
| team_name         | character | Team mascot/name.            |
| team_abbreviation | character | Team abbreviation.           |
| team_display_name | character | Team display name.           |
| team_color        | character | Team primary color hex.      |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_transactions())
#> ── NHL Transactions data from ESPN.com ──────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 08:29:56 UTC
#> # A tibble: 25 × 8
#>    date            description team_id team_location team_name team_abbreviation
#>    <chr>           <chr>       <chr>   <chr>         <chr>     <chr>            
#>  1 2026-12-29T08:… Reinstated… 124292  Seattle       Kraken    SEA              
#>  2 2026-12-29T08:… Reinstated… 28      Winnipeg      Jets      WPG              
#>  3 2026-12-29T08:… Placed F M… 27      Nashville     Predators NSH              
#>  4 2026-12-29T08:… Recalled F… 20      Tampa Bay     Lightning TB               
#>  5 2026-12-29T08:… Placed G M… 17      Colorado      Avalanche COL              
#>  6 2026-12-29T08:… Reinstated… 16      Pittsburgh    Penguins  PIT              
#>  7 2026-12-29T08:… Reinstated… 12      New York      Islanders NYI              
#>  8 2026-12-29T08:… Reinstated… 11      New Jersey    Devils    NJ               
#>  9 2026-12-29T08:… Recalled D… 10      Montreal      Canadiens MTL              
#> 10 2026-12-29T08:… Placed F M… 6       Edmonton      Oilers    EDM              
#> # ℹ 15 more rows
#> # ℹ 2 more variables: team_display_name <chr>, team_color <chr>
# }
```
