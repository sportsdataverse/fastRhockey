# **Get ESPN MCH / WCH Players Index**

Returns a paginated index of MCH athletes from ESPN. This is a
site_v2-named parity alias for athletes_index; both wrap the same
`core_v2 /athletes` backing endpoint. Prefer athletes_index for the
established function with the same interface.

## Usage

``` r
espn_mch_players_index(
  active = TRUE,
  limit = 100,
  page = 1,
  follow_links = FALSE,
  ...
)

espn_wch_players_index(
  active = TRUE,
  limit = 100,
  page = 1,
  follow_links = FALSE,
  ...
)
```

## Arguments

- active:

  Filter by active status. `TRUE` (default) = active players only;
  `FALSE` = inactive only; `NULL` = no filter.

- limit:

  Number of athletes per page (default `100`; max ~200).

- page:

  Page number (default `1`). Use the `page_count` column in the result
  to determine the total number of pages.

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per athlete in the requested
page:

|            |           |                                             |
|------------|-----------|---------------------------------------------|
| col_name   | types     | description                                 |
| ref        | character | `$ref` URL for the athlete object.          |
| athlete_id | character | ESPN athlete id parsed from the `$ref` URL. |
| active     | logical   | The `active` filter value echoed from arg.  |
| page       | integer   | The `page` value echoed from arg.           |
| count      | integer   | Total athlete count matching the filter.    |
| page_count | integer   | Total number of pages.                      |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_players_index()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_players_index.md)
(columns inherited); a collection may be empty.

`espn_wch_players_index()` is the same wrapper for women's college
hockey (league slug `womens-college-hockey`): same arguments, same
columns.

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|  |  |  |
|----|----|----|
| col_name | types | description |
| display_name | character | Display name. |
| first_name | character | First name. |
| full_name | character | Full name. |
| last_name | character | Last name. |
| short_name | character | Short name. |
| active | logical | Whether the player is active now. |
| age | integer | Age now. |
| alternate_id | character | Id in the league's own data feed. |
| alternate_ids_sdr | character | Id in the league's own data feed. |
| athlete_active | logical | Whether the player is active now (`active` echoes the argument). |
| birth_country_abbreviation | character | Country of birth, abbreviated. |
| birth_place_city | character | City of birth. |
| birth_place_country | character | Country of birth. |
| birth_place_state | character | State or province of birth. |
| citizenship | character | Citizenship. |
| date_of_birth | character | Date of birth (ISO 8601). |
| date_of_death | character | Date of death (ISO 8601). |
| debut_year | integer | Year of the league debut. |
| display_height | character | Height as text. |
| display_weight | character | Weight as text. |
| draft_display_text | character | Draft year, round and pick as text. |
| draft_round | integer | Draft round. |
| draft_selection | integer | Overall pick. |
| draft_year | integer | Draft year. |
| experience_years | integer | Years of experience, as of now. |
| guid | character | ESPN's global id. |
| hand_abbreviation | character | Shooting or catching hand, abbreviated. |
| hand_display_value | character | Shooting or catching hand, for display. |
| hand_type | character | Shooting or catching hand. |
| headshot_alt | character | Headshot alt text. |
| headshot_href | character | Headshot image URL. |
| height | numeric | Height in inches. |
| jersey | character | Jersey number, the latest one. |
| linked | logical | Whether ESPN has a page for the player. |
| position_abbreviation | character | Position abbreviation. |
| position_display_name | character | Position display name. |
| position_id | character | Position id. |
| position_leaf | logical | Whether the position has no narrower ones. |
| position_name | character | Position name. |
| slug | character | Name as used in URLs. |
| status_abbreviation | character | Roster status, abbreviated. |
| status_id | character | Roster status id, as of now. |
| status_name | character | Roster status, as of now. |
| status_type | character | Roster status code, as of now. |
| type | character | Kind of record. |
| uid | character | ESPN's unique id. |
| weight | numeric | Weight in pounds. |
| college_ref | character | `$ref` URL for the college. |
| contracts_ref | character | `$ref` URL for the contracts. |
| draft_team_ref | character | `$ref` URL for the draft team. |
| event_log_ref | character | `$ref` URL for the event log. |
| notes_ref | character | `$ref` URL for the notes. |
| position_parent_ref | character | `$ref` URL for the position parent. |
| position_ref | character | `$ref` URL for the position. |
| statistics_ref | character | `$ref` URL for the statistics. |
| statisticslog_ref | character | `$ref` URL for the statisticslog. |
| team_ref | character | `$ref` URL for the team. |

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

athletes_index for the established alias.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_players_index(active = TRUE, limit = 10, page = 1))
#> ── MENS-COLLEGE-HOCKEY Players Index data from ESPN.com ─── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 23:00:54 UTC
#> # A tibble: 10 × 6
#>    ref                                  athlete_id active  page count page_count
#>    <chr>                                <chr>      <lgl>  <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/… 2229972    TRUE       1  1289        129
#>  2 http://sports.core.api.espn.com/v2/… 2335087    TRUE       1  1289        129
#>  3 http://sports.core.api.espn.com/v2/… 2501229    TRUE       1  1289        129
#>  4 http://sports.core.api.espn.com/v2/… 2501230    TRUE       1  1289        129
#>  5 http://sports.core.api.espn.com/v2/… 2501231    TRUE       1  1289        129
#>  6 http://sports.core.api.espn.com/v2/… 2501232    TRUE       1  1289        129
#>  7 http://sports.core.api.espn.com/v2/… 2501233    TRUE       1  1289        129
#>  8 http://sports.core.api.espn.com/v2/… 2501234    TRUE       1  1289        129
#>  9 http://sports.core.api.espn.com/v2/… 2501236    TRUE       1  1289        129
#> 10 http://sports.core.api.espn.com/v2/… 2564162    TRUE       1  1289        129
# }
# \donttest{
  try(espn_wch_players_index(active = TRUE, limit = 10, page = 1))
#> ── WOMENS-COLLEGE-HOCKEY Players Index data from ESPN.com ──────────────────────
#> ℹ Data updated: 2026-12-30 23:00:54 UTC
#> # A tibble: 10 × 6
#>    ref                                  athlete_id active  page count page_count
#>    <chr>                                <chr>      <lgl>  <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/… 4913605    TRUE       1   621         63
#>  2 http://sports.core.api.espn.com/v2/… 4913613    TRUE       1   621         63
#>  3 http://sports.core.api.espn.com/v2/… 4914252    TRUE       1   621         63
#>  4 http://sports.core.api.espn.com/v2/… 4915359    TRUE       1   621         63
#>  5 http://sports.core.api.espn.com/v2/… 4915887    TRUE       1   621         63
#>  6 http://sports.core.api.espn.com/v2/… 4915895    TRUE       1   621         63
#>  7 http://sports.core.api.espn.com/v2/… 4916857    TRUE       1   621         63
#>  8 http://sports.core.api.espn.com/v2/… 4916861    TRUE       1   621         63
#>  9 http://sports.core.api.espn.com/v2/… 4916878    TRUE       1   621         63
#> 10 http://sports.core.api.espn.com/v2/… 5263049    TRUE       1   621         63
# }
```
