# **Get ESPN NHL Season Group Children (core-v2)**

**Get ESPN NHL Season Group Children (core-v2)**

## Usage

``` r
espn_nhl_season_group_children(
  season = most_recent_nhl_season(),
  season_type = 2,
  group_id,
  follow_links = FALSE,
  ...
)
```

## Arguments

- season:

  Season end-year (e.g. `2026`). Defaults to
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).

- season_type:

  Season type code: `1`=pre-season, `2`=regular season, `3`=post-season.
  Defaults to `2`.

- group_id:

  ESPN group identifier (integer or character). Pass a conference-level
  `group_id` from
  [`espn_nhl_season_groups()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_season_groups.md)
  to retrieve its child divisions.

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per child group (division under
a conference). Conference-level groups typically have 2 division
children each:

|                |           |                                            |
|----------------|-----------|--------------------------------------------|
| col_name       | types     | description                                |
| ref            | character | `$ref` URL for the child group object.     |
| child_group_id | character | Child group id parsed from the `$ref` URL. |
| season         | integer   | Season year (echoed from arg).             |
| season_type    | integer   | Season type code (echoed from arg).        |
| group_id       | integer   | Parent group id (echoed from arg).         |
| count          | integer   | Total children in the collection.          |
| page_count     | integer   | Total pages in the collection.             |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|               |           |                                    |
|---------------|-----------|------------------------------------|
| col_name      | types     | description                        |
| name          | character | Name.                              |
| abbreviation  | character | Abbreviation.                      |
| is_conference | logical   | Whether the group is a conference. |
| slug          | character | Name as used in URLs.              |
| uid           | character | ESPN's unique id.                  |
| children_ref  | character | `$ref` URL for the children.       |
| parent_ref    | character | `$ref` URL for the parent.         |
| season_ref    | character | `$ref` URL for the season.         |
| standings_ref | character | `$ref` URL for the standings.      |
| teams_ref     | character | `$ref` URL for the teams.          |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try({
    grps <- espn_nhl_season_groups(season = 2026, season_type = 2)
    espn_nhl_season_group_children(season = 2026, season_type = 2,
                                    group_id = grps$group_id[1])
  })
#> ── NHL Season Group Children data from ESPN core-v2 ─────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:37:41 UTC
#> # A tibble: 2 × 7
#>   ref                child_group_id season season_type group_id count page_count
#>   <chr>              <chr>           <int>       <int>    <int> <int>      <int>
#> 1 http://sports.cor… 32               2026           2        7     2          1
#> 2 http://sports.cor… 33               2026           2        7     2          1
# }
```
