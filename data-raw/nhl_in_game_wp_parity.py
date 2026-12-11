"""Build tests/testthat/fixtures/nhl/in_game_wp_parity.csv: real NHL plays scored by sportsdataverse-py.

Every non-shift play of four 2025-26 games -- 2025020001 (regulation, 3-2), 2025020008 (overtime,
4-3), 2025020006 (shootout) and the first regulation game of the season with a pulled goalie --
with the columns ``.nhl_gs_win_prob()`` reads and sportsdataverse-py's ``nhl_in_game_win_prob``
at the constant home-ice prior (``win_prob_from_margin(hfa)``, the published pbp columns' prior).
``test-game_story.R`` checks fastRhockey scores every play the same.

Run with a sportsdataverse-py environment that has the model being ported:

    <sdv-py>/.venv/Scripts/python.exe data-raw/nhl_in_game_wp_parity.py <dir of play_by_play_2026.parquet>
"""

from __future__ import annotations

import sys
from pathlib import Path

import polars as pl

from sportsdataverse.nhl.nhl_market import nhl_in_game_win_prob, win_prob_from_margin
from sportsdataverse.nhl.nhl_prediction_constants import get_constants

COLS = ["game_id", "event_idx", "period", "game_seconds_remaining", "home_score", "away_score",
        "home_skaters", "away_skaters", "home_goalie_in", "away_goalie_in"]  # fmt: skip
OUT = (
    Path(__file__).resolve().parents[1]
    / "tests/testthat/fixtures/nhl/in_game_wp_parity.csv"
)

pbp = pl.read_parquet(Path(sys.argv[1]) / "play_by_play_2026.parquet").filter(
    pl.col("event_type") != "CHANGE", pl.col("game_id").is_not_null()
)
games = [2025020001, 2025020008, 2025020006]
pulled = (
    pbp.filter(
        pl.col("game_id").cast(pl.Int64).is_between(2025020001, 2025021312),
        ~pl.col("game_id").cast(pl.Int64).is_in(games),
        (pl.col("home_goalie_in") == 0) | (pl.col("away_goalie_in") == 0),
        pl.col("period") == 3,
    )
    .group_by("game_id")
    .agg(pl.col("period").max())
    .join(
        pbp.group_by("game_id").agg(pl.col("period").max().alias("last")), on="game_id"
    )
    .filter(pl.col("last") == 3)["game_id"]
    .sort()[0]
)
games.append(int(pulled))
prior = win_prob_from_margin(get_constants("nhl").hfa)
out = []
for g in games:
    p = pbp.filter(pl.col("game_id").cast(pl.Int64) == g).sort("event_idx")
    out.append(
        p.select(COLS).with_columns(pl.Series("wp", nhl_in_game_win_prob(p, prior)))
    )
df = pl.concat(out).with_columns(
    pl.col("game_id").cast(pl.Int64), pl.col("event_idx").cast(pl.Int64)
)
df.write_csv(OUT, float_precision=17)
print(f"{OUT}: {df.height} plays, games {games}, prior {prior!r}")
