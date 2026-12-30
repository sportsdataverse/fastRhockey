# **NHL Analytics Loaders Overview**

Loaders for the NHL analytics that sportsdataverse-py computes and
`fastRhockey-nhl-data` publishes to
`sportsdataverse/sportsdataverse-data`, one release tag per analytic,
named after the sportsdataverse-py function. Each season is
`{tag}_{season}.{rds,csv,parquet}` (`season` is the end year), and
`{tag}_manifest.json` records the sportsdataverse-py commit, the
producer commit and each file's sha256. The loaders read the `.rds`
files through the same helper as
[`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md),
so they share its season checks, progress bar, database option and
default-season fallback.

## Details

### **Loader catalog**

|  |  |  |  |
|----|----|----|----|
| Function | Release tag | One row per | sportsdataverse-py |
| [`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md) | `nhl_goalie_gsax` | goalie-season | [`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md) |
| [`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md) | `nhl_special_teams_value` | skater-season | [`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md) |
| [`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md) | `nhl_team_ratings` | team and game date (as of that date) | [`nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md) |
| [`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md) | `nhl_game_predictions` | game (pregame) | [`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md) |
| [`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md) | `nhl_score_distribution` | game and final score | [`nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md) |
| [`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md) | `nhl_total_goals_distribution` | game and total goals | [`nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md) |
| [`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md) | `nhl_skater_rapm` | skater-season | [`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md) |
| [`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md) | `nhl_unit_ratings` | forward line or defense pair, team and season | [`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md) |
| [`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md) | `nhl_skater_war` | skater-season | [`nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_war.md) |
| [`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md) | `nhl_player_props` | player, game and statistic (pregame) | [`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md) |

The pregame tables are as of each game date: the ratings for date `d`
use only games before `d`, and that date's predictions use only those
ratings. A season's first game date has no ratings, so its games have no
prediction rows. A player projection uses only that player's earlier
games.

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md)
