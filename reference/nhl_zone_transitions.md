# **NHL zone entries and exits**

Each player's entries into the offensive zone, split into controlled and
dumped in, exits from the defensive zone, and what they are worth in
expected goals. A port of sportsdataverse-py's `nhl_zone_transitions()`.

The feed does not record entries, so these are read off the plays that
show who has the puck. A team's play in the offensive zone after one of
its own in the neutral or defensive zone is an entry; one in the neutral
zone after the defensive zone is an exit. A team's first such play of a
period is neither. An entry is controlled when the same team also makes
the very next such play within four seconds. Treat the controlled share
as an approximation, or pass `tags`.

## Usage

``` r
nhl_zone_transitions(pbp, tags = NULL)
```

## Arguments

- pbp:

  [`nhl_microstat_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
  output.

- tags:

  Optional hand-tagged entries (`game_id`, `event_idx`, `controlled`),
  which replace the guess for the plays they name.

## Value

A tibble, one row per player, in decreasing `entry_value`:

|  |  |  |
|----|----|----|
| col_name | type | description |
| player_id | integer | NHL player id. |
| controlled_entries | integer | Entries with the puck kept. |
| dump_entries | integer | Other entries. |
| exits | integer | Exits from the defensive zone. |
| controlled_entry_rate | double | Controlled share of entries; `NaN` with none. |
| entry_value | double | Expected goals from the entries. |
| exit_value | double | Expected goals from the exits. |

## Details

A play with no faceoff winner or shooter (a goal, a giveaway or a
takeaway) belongs to nobody here. sportsdataverse-py returns those in a
row with no player; this function leaves that row out.

## See also

[`nhl_faceoff_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_faceoff_value.md).

## Examples

``` r
# \donttest{
  try(nhl_zone_transitions(nhl_microstat_pbp(2023020001:2023020005)))
#> # A tibble: 94 × 7
#>    player_id controlled_entries dump_entries exits controlled_entry_rate
#>        <int>              <int>        <int> <int>                 <dbl>
#>  1   8471675                  2            3     0                 0.4  
#>  2   8476905                  2            2     2                 0.5  
#>  3   8480801                  2            2     0                 0.5  
#>  4   8477404                  2            1     0                 0.667
#>  5   8476981                  1            3     0                 0.25 
#>  6   8477479                  1            3     0                 0.25 
#>  7   8475855                  1            2     0                 0.333
#>  8   8476826                  1            2     0                 0.333
#>  9   8477503                  1            2     0                 0.333
#> 10   8478178                  1            2     0                 0.333
#> # ℹ 84 more rows
#> # ℹ 2 more variables: entry_value <dbl>, exit_value <dbl>
# }
```
