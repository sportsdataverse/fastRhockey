# **PWHL Analytics Loaders Overview**

Loaders for the PWHL analytics that sportsdataverse-py computes and
`fastRhockey-pwhl-data` publishes to
`sportsdataverse/sportsdataverse-data`, one release tag per analytic,
named after the sportsdataverse-py function. Each season is
`{tag}_{season}.{rds,csv,parquet}` (`season` is the end year), and
`{tag}_manifest.json` records the sportsdataverse-py commit, the
producer commit and each file's sha256. The loaders read the `.rds`
files through the same helper as
[`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md).

## Details

### **Loader catalog**

|  |  |  |  |
|----|----|----|----|
| Function | Release tag | One row per | sportsdataverse-py |
| [`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md) | `pwhl_special_teams_value` | skater-season | [`pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md) |
| [`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md) | `pwhl_team_ratings` | team and game date (as of that date) | [`pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md) |
| [`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md) | `pwhl_game_predictions` | game (pregame) | [`pwhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md) |
| [`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md) | `pwhl_upcoming_predictions` | game still to be played | `pwhl_upcoming_predictions()` |

The pregame tables are as of each game date: the ratings for date `d`
use only games before `d`, and that date's predictions use only those
ratings. A season's first game date has no ratings, so its games have no
prediction rows. The upcoming forecasts use the ratings of the day the
file was built. The PWHL has no xG model of its own: its ratings rest on
sportsdataverse-py's on-demand PWHL shot-quality fit.

## See also

Other PWHL Analytics Loaders:
[`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md),
[`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md),
[`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md)
