# **NHL expected assists**

Each player's first and second assists beside an expected number, where
an assist on a more dangerous shot counts for more. A port of
sportsdataverse-py's `nhl_expected_assists()`.

A goal's danger is its shot's expected goals divided by the average over
the goals in `pbp`, from a logistic model of distance, angle and shot
type fitted on the shots in `pbp`. So expected and real assists add up
to about the same number. A positive `assists_above_expected` means the
player's assisted goals came from less dangerous shots than the average
goal.

## Usage

``` r
nhl_expected_assists(pbp)
```

## Arguments

- pbp:

  [`nhl_microstat_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
  output.

## Value

A tibble, one row per player with an assist, in decreasing
`assists_above_expected`:

|                        |         |                                  |
|------------------------|---------|----------------------------------|
| col_name               | type    | description                      |
| player_id              | integer | NHL player id.                   |
| primary_assists        | integer | First assists.                   |
| secondary_assists      | integer | Second assists.                  |
| x_primary_assists      | double  | Expected first assists.          |
| x_secondary_assists    | double  | Expected second assists.         |
| assists_above_expected | double  | Assists less expected assists.   |
| primary_share          | double  | First assists as a share of all. |

## Details

sportsdataverse-py stops its fit at scikit-learn's tolerance; this one
is solved to rounding. On 60 games the two differ by at most 0.013 in
each kind of expected assist.

## See also

[`nhl_faceoff_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_faceoff_value.md).

## Examples

``` r
# \donttest{
  try(nhl_expected_assists(nhl_microstat_pbp(2023020001:2023020005)))
#> # A tibble: 49 × 7
#>    player_id primary_assists secondary_assists x_primary_assists
#>        <int>           <int>             <int>             <dbl>
#>  1   8475906               2                 0             0.722
#>  2   8475166               1                 2             0.794
#>  3   8476905               0                 1             0    
#>  4   8476869               0                 1             0    
#>  5   8480039               1                 0             0.158
#>  6   8473533               0                 1             0    
#>  7   8475855               1                 0             0.164
#>  8   8475913               1                 1             0.104
#>  9   8475167               1                 0             0.337
#> 10   8475188               1                 0             0.369
#> # ℹ 39 more rows
#> # ℹ 3 more variables: x_secondary_assists <dbl>, assists_above_expected <dbl>,
#> #   primary_share <dbl>
# }
```
