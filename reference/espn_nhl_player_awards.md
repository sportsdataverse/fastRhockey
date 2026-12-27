# **Get ESPN NHL Player Awards (core-v2)**

**Get ESPN NHL Player Awards (core-v2)**

## Usage

``` r
espn_nhl_player_awards(athlete_id, follow_links = FALSE, ...)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per award, or an empty data
frame if the athlete has no award entries. Each `$ref` follows to a
season-award object (e.g. Hart Trophy, Conn Smythe, etc.).

|            |           |                                      |
|------------|-----------|--------------------------------------|
| col_name   | types     | description                          |
| ref        | character | `$ref` URL for the award object.     |
| award_id   | character | Award id parsed from the `$ref` URL. |
| athlete_id | character | ESPN athlete id (echoed from arg).   |
| count      | integer   | Total award count.                   |
| page_count | integer   | Total page count.                    |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|             |           |                            |
|-------------|-----------|----------------------------|
| col_name    | types     | description                |
| name        | character | Name.                      |
| description | character | Description.               |
| season_ref  | character | `$ref` URL for the season. |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_player_awards(athlete_id = "3114"))
#> ── NHL Player Awards data from ESPN core-v2 ─────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 18:57:31 UTC
#> # A tibble: 21 × 5
#>    ref                                      award_id athlete_id count page_count
#>    <chr>                                    <chr>    <chr>      <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/spor… 498      3114          21          1
#>  2 http://sports.core.api.espn.com/v2/spor… 109      3114          21          1
#>  3 http://sports.core.api.espn.com/v2/spor… 197      3114          21          1
#>  4 http://sports.core.api.espn.com/v2/spor… 498      3114          21          1
#>  5 http://sports.core.api.espn.com/v2/spor… 197      3114          21          1
#>  6 http://sports.core.api.espn.com/v2/spor… 497      3114          21          1
#>  7 http://sports.core.api.espn.com/v2/spor… 498      3114          21          1
#>  8 http://sports.core.api.espn.com/v2/spor… 106      3114          21          1
#>  9 http://sports.core.api.espn.com/v2/spor… 110      3114          21          1
#> 10 http://sports.core.api.espn.com/v2/spor… 112      3114          21          1
#> # ℹ 11 more rows
# }
```
