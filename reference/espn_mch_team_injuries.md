# **Get ESPN MCH / WCH Team Injuries**

**Get ESPN MCH / WCH Team Injuries**

## Usage

``` r
espn_mch_team_injuries(team_id, ...)

espn_wch_team_injuries(team_id, ...)
```

## Arguments

- team_id:

  ESPN team identifier (character or numeric, e.g. `"104"` for Chicago
  Blackhawks).

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per injury entry when data is
available. The `/injuries` endpoint currently returns an empty response
for MCH; an empty tibble is returned with a cli warning. Columns when
populated include `team_id`, `athlete_id`, `athlete_display_name`,
`athlete_position`, `injury_type`, `injury_status`, `injury_date`, and
`injury_description`.

Columns when populated:

|  |  |  |
|----|----|----|
| col_name | type | description |
| team_id | character | ESPN team identifier (echoed from the argument). |
| athlete_id | character | ESPN athlete identifier. |
| athlete_display_name | character | Athlete display name. |
| athlete_position | character | Athlete position. |
| injury_type | character | Injury type. |
| injury_status | character | Injury status. |
| injury_date | character | Injury date. |
| injury_description | character | Long comment or description. |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_team_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_team_injuries.md)
(columns inherited); a collection may be empty.

`espn_wch_team_injuries()` is the same wrapper for women's college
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
  try(espn_mch_team_injuries(team_id = "104"))
#> ✖ 2026-12-11 19:34:44.119443: Invalid arguments or no ESPN mens-college-hockey team injuries data for team_id=104 available!
#> ✖ Args: league = "mens-college-hockey", team_id = "104"
#> ✖ Error: HTTP 500 Internal Server Error from https://site.api.espn.com/apis/site/v2/sports/hockey/mens-college-hockey/teams/104/injuries
#> data frame with 0 columns and 0 rows
# }
# \donttest{
  try(espn_wch_team_injuries(team_id = "2137"))
#> ✖ 2026-12-11 19:34:44.22855: Invalid arguments or no ESPN womens-college-hockey team injuries data for team_id=2137 available!
#> ✖ Args: league = "womens-college-hockey", team_id = "2137"
#> ✖ Error: HTTP 500 Internal Server Error from https://site.api.espn.com/apis/site/v2/sports/hockey/womens-college-hockey/teams/2137/injuries
#> data frame with 0 columns and 0 rows
# }
```
