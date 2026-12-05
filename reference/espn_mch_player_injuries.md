# **Get ESPN MCH / WCH Player Injuries (core-v2)**

**Get ESPN MCH / WCH Player Injuries (core-v2)**

## Usage

``` r
espn_mch_player_injuries(athlete_id, season = NULL, ...)

espn_wch_player_injuries(athlete_id, season = NULL, ...)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- season:

  Season end year, four digits (e.g. `2027` for 2026-27). Only ESPN's
  current season lists reports; a past season answers with none. `NULL`
  (the default) uses ESPN's current season from core-v2
  `leagues/{league}/season` (ESPN starts the college season in
  September), read once a day per R session, falling back to
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md)
  (with a message) if that request fails. In a loop over athletes, pass
  `season` explicitly.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per injury report ESPN
currently lists for the athlete under that season (normally only the
latest; ESPN keeps no per-season history there), read from core-v2
`seasons/{season}/athletes/{athlete_id}/injuries` with the columns of
[`espn_nhl_player_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_player_injuries.md),
or an empty [`data.frame()`](https://rdrr.io/r/base/data.frame.html)
when it lists none (always, for a past season). An athlete id ESPN does
not know also answers HTTP 200 with `count` 0, so an empty result does
not show that the athlete exists. The unseasoned
`athletes/{athlete_id}/injuries` answers 404. Use
[`espn_mch_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_injuries.md)
(site-v2) for league-level injury data.

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_player_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_player_injuries.md)
(columns inherited); a collection may be empty.

`espn_wch_player_injuries()` is the same wrapper for women's college
hockey (league slug `womens-college-hockey`): same arguments, same
columns.

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_player_injuries(athlete_id = "5136656"))
#> ! No injury records for athlete 5136656 in the 2027 season.
#> data frame with 0 columns and 0 rows
# }
# \donttest{
  try(espn_wch_player_injuries(athlete_id = "5263060"))
#> ! No injury records for athlete 5263060 in the 2027 season.
#> data frame with 0 columns and 0 rows
# }
```
