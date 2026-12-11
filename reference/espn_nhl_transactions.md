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
#> ℹ Data updated: 2026-12-11 07:39:07 UTC
#> # A tibble: 25 × 8
#>    date            description team_id team_location team_name team_abbreviation
#>    <chr>           <chr>       <chr>   <chr>         <chr>     <chr>            
#>  1 2026-12-10T08:… Recalled F… 124292  Seattle       Kraken    SEA              
#>  2 2026-12-10T08:… Recalled D… 30      Minnesota     Wild      MIN              
#>  3 2026-12-10T08:… Recalled F… 20      Tampa Bay     Lightning TB               
#>  4 2026-12-10T08:… Assigned D… 19      St. Louis     Blues     STL              
#>  5 2026-12-10T08:… Activated … 16      Pittsburgh    Penguins  PIT              
#>  6 2026-12-10T08:… Assigned D… 14      Ottawa        Senators  OTT              
#>  7 2026-12-10T08:… Loaned F R… 11      New Jersey    Devils    NJ               
#>  8 2026-12-10T08:… Moved F Ch… 10      Montreal      Canadiens MTL              
#>  9 2026-12-10T08:… Loaned D T… 9       Dallas        Stars     DAL              
#> 10 2026-12-09T08:… Assigned F… 30      Minnesota     Wild      MIN              
#> # ℹ 15 more rows
#> # ℹ 2 more variables: team_display_name <chr>, team_color <chr>
# }
```
