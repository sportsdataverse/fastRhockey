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
#> ℹ Data updated: 2027-01-01 01:56:06 UTC
#> # A tibble: 25 × 8
#>    date            description team_id team_location team_name team_abbreviation
#>    <chr>           <chr>       <chr>   <chr>         <chr>     <chr>            
#>  1 2026-12-31T08:… Assigned D… 37      Vegas         Golden K… VGK              
#>  2 2026-12-31T08:… Assigned F… 20      Tampa Bay     Lightning TB               
#>  3 2026-12-31T08:… Activated … 16      Pittsburgh    Penguins  PIT              
#>  4 2026-12-31T08:… Placed Ds … 13      New York      Rangers   NYR              
#>  5 2026-12-31T08:… Placed D R… 12      New York      Islanders NYI              
#>  6 2026-12-31T08:… Activated … 9       Dallas        Stars     DAL              
#>  7 2026-12-31T08:… Activated … 8       Los Angeles   Kings     LA               
#>  8 2026-12-31T08:… Signed D K… 7       Carolina      Hurrican… CAR              
#>  9 2026-12-31T08:… Recalled G… 3       Calgary       Flames    CGY              
#> 10 2026-12-30T08:… Recalled F… 30      Minnesota     Wild      MIN              
#> # ℹ 15 more rows
#> # ℹ 2 more variables: team_display_name <chr>, team_color <chr>
# }
```
