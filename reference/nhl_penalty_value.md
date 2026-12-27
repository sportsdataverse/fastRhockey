# **NHL penalty value**

Each player's penalties drawn and taken, and what the difference is
worth in goals: the net minors times a minor's value plus the net majors
times a major's. A port of sportsdataverse-py's `nhl_penalty_value()`.

## Usage

``` r
nhl_penalty_value(pbp)
```

## Arguments

- pbp:

  [`nhl_microstat_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
  output.

## Value

A tibble, one row per player, in decreasing `net_penalty_value`:

|                   |         |                          |
|-------------------|---------|--------------------------|
| col_name          | type    | description              |
| player_id         | integer | NHL player id.           |
| penalties_drawn   | integer | Minors and majors drawn. |
| penalties_taken   | integer | Minors and majors taken. |
| minors_drawn      | integer | Minors drawn.            |
| minors_taken      | integer | Minors taken.            |
| majors_drawn      | integer | Majors drawn.            |
| majors_taken      | integer | Majors taken.            |
| net_penalties     | integer | Drawn less taken.        |
| net_penalty_value | double  | Expected goals gained.   |

## Details

Minors are the feed's `MIN` and majors its `MAJ`, `MAJ-DBL` and `MATCH`;
bench minors, misconducts and penalty shots count as neither. A penalty
nobody is named for (many list no drawer) leaves that side out, so the
league does not add up to zero.

## See also

[`nhl_faceoff_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_faceoff_value.md).

## Examples

``` r
# \donttest{
  try(nhl_penalty_value(nhl_microstat_pbp(2023020001:2023020005)))
#> # A tibble: 68 × 9
#>    player_id penalties_drawn penalties_taken minors_drawn minors_taken
#>        <int>           <int>           <int>        <int>        <int>
#>  1   8476826               2               0            2            0
#>  2   8484325               2               0            2            0
#>  3   8471215               1               0            1            0
#>  4   8471817               2               1            1            0
#>  5   8474596               1               0            1            0
#>  6   8474673               1               0            1            0
#>  7   8474870               1               0            1            0
#>  8   8475852               1               0            1            0
#>  9   8476448               1               0            1            0
#> 10   8476869               1               0            1            0
#> # ℹ 58 more rows
#> # ℹ 4 more variables: majors_drawn <int>, majors_taken <int>,
#> #   net_penalties <int>, net_penalty_value <dbl>
# }
```
