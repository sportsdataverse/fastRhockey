# **Load NHL team aliases from the SportsDataverse data repo**

Every team id and name CBS, Fox and Yahoo use, and every NHL team id
(the `nhl` rows carry ids only), for an NHL team, keyed on the ESPN team
id, with the seasons the source shows it on that team. Use it to map a
provider's team id or name onto the ESPN `team_id` used by
[`load_nhl_team_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_group_seasons.md).
One season-less file in the `nhl_groups` release tag on the
sportsdataverse-data releases, published by sdv-reference-data.

A source id means something only within its source (Fox 1 is not ESPN
1), so filter on `source` before joining on `source_id`. The CBS, Fox
and Yahoo rows come from one team-directory capture and cover the 2027
(2026-27) season only; the `nhl` rows span every season.

## Usage

``` r
load_nhl_team_aliases(..., dbConnection = NULL, tablename = NULL)
```

## Arguments

- ...:

  Additional arguments passed to an underlying function that writes the
  data into a database.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A data frame (`fastRhockey_data`) with the following columns:

|  |  |  |
|----|----|----|
| col_name | types | description |
| league | character | League key (`nhl`). |
| team_id | character | ESPN team id the alias points to, as a string. It matches `team_id` in [`load_nhl_team_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_group_seasons.md) only on rows whose `team_id_source` is `espn` (that table falls back to NHL ids), so filter that side first. |
| team_id_source | character | Id system of `team_id` (`espn`). |
| source | character | Provider that uses this id or name: `cbs`, `fox`, `nhl` or `yahoo`. |
| source_id | character | The source's own id for the team (e.g. NHL `17` for Detroit). Every NHL row has one. |
| id_kind | character | `team`: `source_id` is the source's id for this team. |
| name_kind | character | Kind of label in `value`: `name` or `abbreviation`; `NA` when the row carries only an id. |
| value | character | The source's own spelling of the name or abbreviation; `NA` when `name_kind` is `NA`. |
| valid_from | integer | First season (end year) the source shows it on that team, inclusive. A gap splits the window into two rows (NHL `17` is Detroit for 1933-2004 and 2006-2027; no 2005 lockout season). |
| valid_to | integer | Last season (end year) the source shows it on that team, inclusive. |
| match_method | character | How the row was tied to the ESPN team, e.g. `curated` (a cited hand-made map: the `nhl` rows) or `exact_name` (normalized name: the directory rows, which may also be `alias` or `dict`). |
| evidence | character | The sdv-reference-data file the row came from, with the captured URL for a directory row. |

## Examples

``` r
# \donttest{
  try(load_nhl_team_aliases())
#> ── NHL team aliases from the SportsDataverse data repo ──── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-05 19:10:20 UTC
#> # A tibble: 269 × 12
#>    league team_id team_id_source source source_id id_kind name_kind    value    
#>    <chr>  <chr>   <chr>          <chr>  <chr>     <chr>   <chr>        <chr>    
#>  1 nhl    1       espn           cbs    373       team    abbreviation BOS      
#>  2 nhl    1       espn           cbs    373       team    name         Boston B…
#>  3 nhl    1       espn           fox    1         team    abbreviation BOS      
#>  4 nhl    1       espn           fox    1         team    name         Boston B…
#>  5 nhl    1       espn           nhl    6         team    NA           NA       
#>  6 nhl    1       espn           nhl    6         team    NA           NA       
#>  7 nhl    1       espn           yahoo  nhl.t.1   team    abbreviation BOS      
#>  8 nhl    1       espn           yahoo  nhl.t.1   team    name         Boston B…
#>  9 nhl    10      espn           cbs    384       team    abbreviation MTL      
#> 10 nhl    10      espn           cbs    384       team    name         Montreal…
#> # ℹ 259 more rows
#> # ℹ 4 more variables: valid_from <int>, valid_to <int>, match_method <chr>,
#> #   evidence <chr>
# }
```
