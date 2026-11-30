"""Re-capture fastRhockey's game-story parity oracle from sdv-py.

Inputs are real released games, projected to the columns ``nhl_pbp_game_story()`` / ``pwhl_game_story()`` read,
and written next to the oracle so the R test replays them without sdv-py or a network:

* NHL: sdv-py's own game-story fixtures (2024-25: 2024020022 a shootout, 2024020009 overtime with a 6v5 goal,
  2024020001 regulation with an empty-net goal), plus from 2025-26 2025020182 (a penalty-shot goal in regulation)
  and 2025030132 (a playoff game into a second overtime). The 2025-26 rows come from the season files
  ``load_nhl_pbp_full`` / ``load_nhl_schedules`` / ``load_nhl_skater_boxscores`` read (``SDV_GS_DATA``).
* PWHL: sdv-py's fixtures (2025: 106 a shootout, 107 overtime, 105 regulation), plus from 2026 277 (a penalty-shot
  goal), 212 (empty-net and short-handed goals) and 341 (three overtimes) from ``load_pwhl_pbp`` /
  ``load_pwhl_schedules`` / ``load_pwhl_skater_boxscores`` / ``load_pwhl_xg_pbp``.

Cases (the ``case`` column of every frame): ``as_released`` (the games as above), ``null_game_id`` (the first three
plays and the first skater row without a ``game_id``: dropped, with a warning), ``tie`` (NHL: 2024020001's finals
both set to the away score: no winner), ``nan_xg`` (NHL: 2024020001's first scored shot with a NaN ``xg``, which a
null check keeps: NaN xG edges, ranked first) and ``no_xg`` (PWHL without ``xg_shots``: no ``xg`` / ``goaltending``
edges).
One parquet per frame, ``game_story_<frame>_oracle.parquet`` (sdv-py's frame with ``case`` and ``league`` in front);
inputs ``{nhl,pwhl}_game_story_<input>.parquet``.

Run from the fastRhockey checkout. Set the two variables first: an inline ``VAR=value cmd`` prefix does not
apply to ``$SDV_PY_ROOT`` in the interpreter path, which bash expands before the assignment. In bash::

    export SDV_PY_ROOT="<sdv-py checkout>"
    export SDV_GS_DATA="<folder with the 2026 season parquets>"
    "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_game_story_oracle.py

In PowerShell::

    $env:SDV_PY_ROOT = '<sdv-py checkout>'
    $env:SDV_GS_DATA = '<folder with the 2026 season parquets>'
    & "$env:SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_game_story_oracle.py
"""

import datetime
import os
import pathlib
import subprocess
import sys
import warnings

SDV_PY = os.environ["SDV_PY_ROOT"]
DATA = pathlib.Path(os.environ["SDV_GS_DATA"])
sys.path.insert(0, SDV_PY)
import polars as pl  # noqa: E402
from sportsdataverse.nhl.nhl_game_story import nhl_game_story  # noqa: E402
from sportsdataverse.pwhl.pwhl_game_story import pwhl_game_story  # noqa: E402

FIX = pathlib.Path(SDV_PY) / "tests" / "fixtures" / "game_story"
OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "game_story"
)
OUT.mkdir(parents=True, exist_ok=True)

COLS = {
    "nhl": {
        "pbp": [
            "game_id",
            "event_idx",
            "period",
            "period_type",
            "period_time",
            "game_seconds_remaining",
            "event_type",
            "event_team_type",
            "description",
            "home_score",
            "away_score",
            "home_skaters",
            "away_skaters",
            "strength_state",
            "home_goalie_in",
            "away_goalie_in",
            "empty_net",
            "xg",
            "x_fixed",
            "y",
        ],
        "schedule": ["game_id", "game_state", "home_score", "away_score"],
        "skater_box": [
            "game_id",
            "team_id",
            "home_away",
            "player_id",
            "player_name",
            "points",
            "goals",
        ],
    },
    "pwhl": {
        "pbp": [
            "game_id",
            "event",
            "team_id",
            "home_team_id",
            "away_team_id",
            "period_of_game",
            "time_of_period",
            "player_name_first",
            "player_name_last",
            "empty_net",
            "penalty_shot",
            "power_play",
            "short_handed",
        ],
        "schedule": [
            "game_id",
            "game_status",
            "home_team_id",
            "away_team_id",
            "home_score",
            "away_score",
        ],
        "skater_box": [
            "game_id",
            "team_id",
            "player_id",
            "first_name",
            "last_name",
            "points",
            "goals",
        ],
        "xg_shots": ["game_id", "team_id", "xg", "goal", "empty_net"],
    },
}
FIXTURE = {
    "nhl": {
        "pbp": "nhl_pbp",
        "schedule": "nhl_schedule",
        "skater_box": "nhl_skater_box",
    },
    "pwhl": {
        "pbp": "pwhl_pbp",
        "schedule": "pwhl_schedule",
        "skater_box": "pwhl_skater_box",
        "xg_shots": "pwhl_xg",
    },
}
SEASON = {
    "nhl": {
        "pbp": "nhl_pbp_full",
        "schedule": "nhl_schedules",
        "skater_box": "nhl_skater_boxscores",
    },
    "pwhl": {
        "pbp": "pwhl_pbp",
        "schedule": "pwhl_schedules",
        "skater_box": "pwhl_skater_boxscores",
        "xg_shots": "pwhl_xg_pbp",
    },
}
EXTRA = {"nhl": [2025020182, 2025030132], "pwhl": [277, 212, 341]}


def _inputs(league: str) -> dict[str, pl.DataFrame]:
    out = {}
    for k, cols in COLS[league].items():
        fx = pl.read_parquet(FIX / f"{FIXTURE[league][k]}_games.parquet").select(cols)
        season = pl.read_parquet(DATA / f"{SEASON[league][k]}_2026.parquet").select(
            cols
        )
        extra = season.filter(
            pl.col("game_id").cast(pl.Int64, strict=False).is_in(EXTRA[league])
        )
        out[k] = pl.concat([fx, extra], how="vertical_relaxed")
    return out


def _null_first(df: pl.DataFrame, n: int) -> pl.DataFrame:
    return df.with_columns(
        pl.when(pl.int_range(pl.len()) < n)
        .then(None)
        .otherwise(pl.col("game_id"))
        .alias("game_id")
    )


def _cases(league: str) -> dict[str, dict[str, pl.DataFrame]]:
    x = _inputs(league)
    cases = {
        "as_released": x,
        "null_game_id": {
            **x,
            "pbp": _null_first(x["pbp"], 3),
            "skater_box": _null_first(x["skater_box"], 1),
        },
    }
    if league == "nhl":
        tie = pl.col("game_id") == 2024020001
        cases["tie"] = {
            **x,
            "schedule": x["schedule"].with_columns(
                pl.when(tie)
                .then(pl.col("away_score"))
                .otherwise(pl.col("home_score"))
                .alias("home_score")
            ),
        }
        # 2024020001's first scored shot with a NaN xg: kept as a shot, so its side's xG edges are NaN
        pbp = x["pbp"]
        first = pbp.filter(tie & pl.col("xg").is_not_null())["event_idx"].min()
        cases["nan_xg"] = {
            **x,
            "pbp": pbp.with_columns(
                pl.when(tie & (pl.col("event_idx") == first))
                .then(float("nan"))
                .otherwise(pl.col("xg"))
                .alias("xg")
            ),
        }
    else:
        cases["no_xg"] = {k: v for k, v in x.items() if k != "xg_shots"}
    return cases


frames: dict[str, list[pl.DataFrame]] = {}
for league in ("nhl", "pwhl"):
    inputs: dict[str, list[pl.DataFrame]] = {}
    for case, x in _cases(league).items():
        for k, v in x.items():
            inputs.setdefault(k, []).append(v.with_columns(pl.lit(case).alias("case")))
        with warnings.catch_warnings():
            warnings.simplefilter(
                "ignore", UserWarning
            )  # the null_game_id case warns by design
            if league == "nhl":
                story = nhl_game_story(x["pbp"], x["schedule"], x["skater_box"])
            else:
                story = pwhl_game_story(
                    x["pbp"], x["schedule"], x["skater_box"], x.get("xg_shots")
                )
        for k, v in story.items():
            frames.setdefault(k, []).append(
                v.with_columns(
                    pl.lit(case).alias("case"), pl.lit(league).alias("league")
                )
            )
    for k, parts in inputs.items():
        df = pl.concat(parts, how="vertical_relaxed").select("case", pl.exclude("case"))
        df.write_parquet(OUT / f"{league}_game_story_{k}.parquet")
        print(league, k, df.height)

for k, parts in frames.items():
    out = pl.concat(parts, how="vertical_relaxed").select(
        "case", "league", pl.exclude("case", "league")
    )
    out.write_parquet(OUT / f"game_story_{k}_oracle.parquet")
    print(k, out.height)
rev = subprocess.check_output(
    ["git", "-C", SDV_PY, "rev-parse", "--short", "HEAD"], text=True
).strip()
# the README records the capture: the sdv-py commit and the date
print(
    "sdv-py",
    rev,
    "polars",
    pl.__version__,
    "captured",
    datetime.date.today().isoformat(),
)
