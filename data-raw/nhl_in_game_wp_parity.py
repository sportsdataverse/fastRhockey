"""Build tests/testthat/fixtures/nhl/in_game_wp_parity.csv: real NHL plays scored by sportsdataverse-py.

Every non-shift play of four 2025-26 games -- 2025020001 (regulation, 3-2), 2025020008 (overtime,
4-3), 2025020006 (shootout) and the first regulation game of the season with a pulled goalie -- and of
the first 2024-25 playoff game that went to a second overtime, every shootout row of eight 2010-11 to 2013-14 games
whose pbp adds the winner's shootout goal to the score (sportsdataverse-py's
``tests/fixtures/nhl_prediction/pbp_shootout_rows_2011_2014.parquet`` games), then edge rows (``edge`` names them):
real plays with one column nulled or pushed out of range, which no released play reaches. Each carries
the columns ``.nhl_gs_win_prob()`` reads and sportsdataverse-py's ``nhl_in_game_win_prob`` at the
constant home-ice prior (``win_prob_from_margin(hfa)``, the published pbp columns' prior).
``test-game_story.R`` checks fastRhockey scores every row the same.

Run with a sportsdataverse-py environment that has the model being ported (it reads the released
``nhl_pbp_full``):

    <sdv-py>/.venv/Scripts/python.exe data-raw/nhl_in_game_wp_parity.py
"""

from __future__ import annotations

import datetime as dt
import subprocess
from pathlib import Path

import polars as pl

import sportsdataverse
from sportsdataverse.nhl.nhl_loaders import load_nhl_pbp_full
from sportsdataverse.nhl.nhl_market import nhl_in_game_win_prob, win_prob_from_margin
from sportsdataverse.nhl.nhl_prediction_constants import get_constants

COLS = ["game_id", "event_idx", "period", "period_type", "game_seconds_remaining", "home_score", "away_score",
        "home_skaters", "away_skaters", "home_goalie_in", "away_goalie_in"]  # fmt: skip
OUT = (
    Path(__file__).resolve().parents[1]
    / "tests/testthat/fixtures/nhl/in_game_wp_parity.csv"
)


def plays(season: int) -> pl.DataFrame:
    pbp = load_nhl_pbp_full(seasons=[season])
    return pbp.filter(
        pl.col("event_type") != "CHANGE", pl.col("game_id").is_not_null()
    ).with_columns(pl.col("game_id").cast(pl.Int64), pl.col("event_idx").cast(pl.Int64))


pbp = plays(2026)
games = [2025020001, 2025020008, 2025020006]
last = pbp.group_by("game_id").agg(pl.col("period").max().alias("last"))
pulled = (
    pbp.filter(
        pl.col("game_id").is_between(2025020001, 2025021312),
        ~pl.col("game_id").is_in(games),
        (pl.col("home_goalie_in") == 0) | (pl.col("away_goalie_in") == 0),
        pl.col("period") == 3,
    )
    .select("game_id")
    .unique()
    .join(last, on="game_id")
    .filter(pl.col("last") == 3)["game_id"]
    .sort()[0]
)
games.append(int(pulled))
prev = plays(2025)
playoff = prev.filter(
    (pl.col("game_id") // 10_000) % 100 == 3
)  # 2024030xxx: the 2024-25 playoffs
multi_ot = (
    playoff.group_by("game_id")
    .agg(pl.col("period").max())
    .filter(pl.col("period") >= 5)["game_id"]
    .sort()[0]
)
# sportsdataverse-py's tools/models/nhl_prediction/build_shootout_fixture.py picks these: a home and an away
# shootout win per season whose shootout rows stop being tied
SHOOTOUT_GAMES = [2010020008, 2010020015, 2011020003, 2011020020, 2012020010, 2012020020, 2013020009, 2013020011]
old_shootouts = pl.concat([
    plays(season).filter(pl.col("game_id").is_in(SHOOTOUT_GAMES), pl.col("period_type") == "SHOOTOUT").select(COLS)
    for season in (2011, 2012, 2013, 2014)
])
assert old_shootouts["game_id"].n_unique() == len(SHOOTOUT_GAMES)
real = pl.concat([
    pbp.filter(pl.col("game_id").is_in(games)).select(COLS),
    prev.filter(pl.col("game_id") == multi_ot).select(COLS),
    old_shootouts.cast(pbp.select(COLS).schema),
]).sort("game_id", "event_idx").select(COLS).with_columns(pl.lit("").alias("edge"))  # fmt: skip

# one real play per edge, with one column nulled or pushed out of range
reg = real.filter(
    pl.col("period") == 2, pl.col("home_score") == pl.col("away_score")
).head(1)
ot_goal = real.filter(
    pl.col("period") == 4, pl.col("home_score") != pl.col("away_score")
).head(1)
ot_tied = real.filter(pl.col("period") >= 4, pl.col("home_score") == pl.col("away_score"),
                      pl.col("period_type") != "SHOOTOUT").head(1)  # fmt: skip
p3_pulled = real.filter(pl.col("period") == 3, pl.col("home_goalie_in") == 0).head(1)
shootout = real.filter(pl.col("game_id") == 2025020006, pl.col("period_type") == "SHOOTOUT").head(1)
nulls = {c: pl.lit(None, dtype=real.schema[c]) for c in COLS}
edges = [
    ("null period", reg, {"period": nulls["period"]}),
    ("null clock in regulation", reg, {"game_seconds_remaining": nulls["game_seconds_remaining"]}),
    ("null clock in a tied overtime", ot_tied, {"game_seconds_remaining": nulls["game_seconds_remaining"]}),
    ("null clock after an overtime goal", ot_goal, {"game_seconds_remaining": nulls["game_seconds_remaining"]}),
    ("null skaters after an overtime goal", ot_goal, {"home_skaters": nulls["home_skaters"]}),
    ("null skaters in regulation", reg, {"away_skaters": nulls["away_skaters"]}),
    ("null goalie_in with the goalie pulled", p3_pulled, {"home_goalie_in": nulls["home_goalie_in"]}),
    ("clock below 0 in regulation", reg, {"game_seconds_remaining": pl.lit(-5, dtype=real.schema["game_seconds_remaining"])}),
    ("clock above 3600 in regulation", reg.with_columns(pl.lit(1, dtype=real.schema["period"]).alias("period")),
     {"game_seconds_remaining": pl.lit(4000, dtype=real.schema["game_seconds_remaining"])}),
    ("tied end of regulation", reg.with_columns(pl.lit(3, dtype=real.schema["period"]).alias("period")),
     {"game_seconds_remaining": pl.lit(0, dtype=real.schema["game_seconds_remaining"])}),
    ("shootout attempt without period_type", shootout, {"period_type": nulls["period_type"]}),
    ("untied shootout row without period_type", old_shootouts.filter(pl.col("home_score") != pl.col("away_score")).head(1),
     {"period_type": nulls["period_type"]}),
    ("null score in a tied overtime", ot_tied, {"home_score": nulls["home_score"]}),
    ("null score in regulation", reg, {"away_score": nulls["away_score"]}),
]  # fmt: skip
edge_rows = []
for name, row, change in edges:
    assert row.height == 1, name
    edge_rows.append(row.with_columns(**change, edge=pl.lit(name)))

prior = win_prob_from_margin(get_constants("nhl").hfa)
out = []
for g, p in pl.concat([real, *edge_rows]).group_by(
    "game_id", "edge", maintain_order=True
):
    out.append(
        p.with_columns(pl.Series("wp", nhl_in_game_win_prob(p, prior)["home_win_prob"]))
    )
df = pl.concat(out)
df.write_csv(OUT, float_precision=17)
src = Path(sportsdataverse.__file__).resolve().parents[1]
sha = subprocess.run(
    ["git", "-C", str(src), "rev-parse", "--short=11", "HEAD"],
    capture_output=True,
    text=True,
)
print(
    f"{OUT}: {df.height} rows ({len(edge_rows)} edge rows), games {[*games, multi_ot, *SHOOTOUT_GAMES]}, prior {prior!r}"
)
print(
    f"captured {dt.date.today().isoformat()} from sportsdataverse-py {sha.stdout.strip()} (polars {pl.__version__})"
)
