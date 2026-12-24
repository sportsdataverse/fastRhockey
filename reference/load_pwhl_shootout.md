# **Load fastRhockey PWHL shootout summaries**

Helper that loads multiple seasons of PWHL shootout-attempt data from
the
[sportsdataverse-data](https://github.com/sportsdataverse/sportsdataverse-data)
releases either into memory or writes it into a database.

Source release tag: `pwhl_shootout`. File naming convention:
`shootout_summary_{end_year}.rds`. Not every season has a file: 2026 is
the first one published.

## Usage

``` r
load_pwhl_shootout(
  seasons = most_recent_pwhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit years associated with given PWHL seasons. (Min:
  2026)

- ...:

  Additional arguments (currently unused; kept for API symmetry).

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the shootout data table within the database

## Value

A data frame (`fastRhockey_data`) with one row per shootout attempt and
the following columns:

|               |           |                                     |
|---------------|-----------|-------------------------------------|
| col_name      | types     | description                         |
| game_id       | integer   | Unique game identifier.             |
| round         | integer   | Shootout round number.              |
| team_side     | character | Shooting team side ("home"/"away"). |
| shooter_id    | integer   | Shooter player identifier.          |
| shooter_first | character | Shooter first name.                 |
| shooter_last  | character | Shooter last name.                  |
| goalie_id     | integer   | Opposing goalie identifier.         |
| goalie_first  | character | Opposing goalie first name.         |
| goalie_last   | character | Opposing goalie last name.          |
| is_goal       | integer   | Whether the attempt scored (1/0).   |

## Examples

``` r
# \donttest{
  try(load_pwhl_shootout(2026))
#> ── PWHL shootout summary ────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-24 00:21:03 UTC
#> # A tibble: 1 × 10
#>   game_id round team_side shooter_id shooter_first shooter_last goalie_id
#>     <int> <int> <chr>          <int> <chr>         <chr>            <int>
#> 1     269     1 home             243 Ella          Huber              228
#> # ℹ 3 more variables: goalie_first <chr>, goalie_last <chr>, is_goal <int>
# }
```
