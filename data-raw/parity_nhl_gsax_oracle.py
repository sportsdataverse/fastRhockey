"""Re-capture fastRhockey's ``nhl_goalie_gsax()`` parity oracle from sdv-py.

The input is six real 2025-26 games from the ``load_nhl_pbp_full`` season file (``play_by_play_2026.parquet``),
picked by the rules in ``pick_games()`` so the fixture covers:

* a shootout (its ``GOAL`` rows carry no xG, so they must not count),
* a penalty shot (a ``1v0`` shot outside the shootout; scored by the special-teams booster, because its
  ``secondary_type`` is the shot type and the ``"Penalty Shot"`` constant override never matches),
* a mid-game goalie change (two goalies on one side, each with its own TOI span),
* an empty-net goal (no defending goalie, so the shot is dropped), and
* two more games of one team, so that goalie's GSAx and TOI sum over three games.

Outputs, in ``tests/testthat/fixtures/nhl_gsax/``:

* ``nhl_gsax_pbp.parquet``: the input rows, every column (the R xG prep reads many).
* ``nhl_gsax_xg.parquet``: ``game_id``, ``event_id``, ``xg`` from sdv-py ``nhl_xg()`` on that input, so the R test
  can check the aggregation offline and, when the models load, the R rescoring too.
* ``nhl_gsax_oracle.parquet``: sdv-py ``nhl_goalie_gsax()`` on the same input.

Run from the fastRhockey checkout. Set the two variables first. In bash::

    export SDV_PY_ROOT="<sdv-py checkout>"
    export SDV_GSAX_DATA="<folder holding play_by_play_2026.parquet>"
    "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_nhl_gsax_oracle.py

``SDV_PY_ROOT`` can be a worktree without its own venv; then run another sdv-py checkout's interpreter, which
imports from ``SDV_PY_ROOT`` because the script puts it first on ``sys.path``.
"""

import datetime
import hashlib
import os
import pathlib
import subprocess
import sys

SDV_PY = os.environ["SDV_PY_ROOT"]
DATA = pathlib.Path(os.environ["SDV_GSAX_DATA"])
sys.path.insert(0, SDV_PY)
import polars as pl  # noqa: E402
from sportsdataverse.nhl.nhl_gsax import nhl_goalie_gsax  # noqa: E402
from sportsdataverse.nhl.nhl_xg import nhl_xg  # noqa: E402

OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "nhl_gsax"
)
OUT.mkdir(parents=True, exist_ok=True)


def pick_games(pbp: pl.DataFrame) -> list[int]:
    """Pick the six games by rule, deterministically (smallest game_id per rule)."""
    reg = pbp.filter(pl.col("game_id") < 2025030000)
    shootout = reg.filter(pl.col("period_type") == "SHOOTOUT")["game_id"].min()
    # A penalty shot in this release is a 1v0 shot outside the shootout. Its secondary_type is the shot type, so
    # nhl_xg's "Penalty Shot" override never fires and the special-teams booster scores it, in both languages.
    pen_shot = reg.filter(
        (pl.col("strength_state") == "1v0") & (pl.col("period_type") != "SHOOTOUT")
    )["game_id"].min()
    two_goalies = (
        reg.filter(pl.col("home_goalie_id").is_not_null())
        .group_by("game_id")
        .agg(n=pl.col("home_goalie_id").n_unique())
        .filter(pl.col("n") > 1)["game_id"]
        .min()
    )
    en_goal = reg.filter(
        (pl.col("event_type") == "GOAL")
        & (pl.col("period_type") != "SHOOTOUT")
        & (
            (
                (pl.col("event_team_abbr") == pl.col("home_abbr"))
                & pl.col("away_goalie_id").is_null()
            )
            | (
                (pl.col("event_team_abbr") == pl.col("away_abbr"))
                & pl.col("home_goalie_id").is_null()
            )
        )
    )["game_id"].min()
    picked = [shootout, pen_shot, two_goalies, en_goal]
    # Two more games of the shootout game's home team, so its goalie repeats.
    team = reg.filter(pl.col("game_id") == shootout)["home_abbr"][0]
    more = (
        reg.filter(
            ((pl.col("home_abbr") == team) | (pl.col("away_abbr") == team))
            & ~pl.col("game_id").is_in(picked)
        )["game_id"]
        .unique()
        .sort()
        .head(2)
        .to_list()
    )
    return sorted({int(g) for g in picked + more})


def sha256(path: pathlib.Path) -> str:
    """Hex sha256 of a file, to tie the capture to the release asset it read."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main() -> None:
    dirty = subprocess.run(
        ["git", "-C", SDV_PY, "status", "--porcelain", "--untracked-files=no"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()
    if dirty:
        sys.exit(
            f"SDV_PY_ROOT has uncommitted changes; capture from a clean checkout: {dirty}"
        )
    season_file = DATA / "play_by_play_2026.parquet"
    pbp = pl.read_parquet(season_file)
    games = pick_games(pbp)
    sub = pbp.filter(pl.col("game_id").is_in(games)).sort("game_id", "event_idx")
    scored = nhl_xg(sub)
    oracle = nhl_goalie_gsax(sub, pl.DataFrame()).sort("player_id")
    sub.write_parquet(OUT / "nhl_gsax_pbp.parquet")
    scored.select("game_id", "event_id", "xg").write_parquet(
        OUT / "nhl_gsax_xg.parquet"
    )
    oracle.write_parquet(OUT / "nhl_gsax_oracle.parquet")
    sha = subprocess.run(
        ["git", "-C", SDV_PY, "rev-parse", "--short=11", "HEAD"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()
    from sportsdataverse.nhl.nhl_player_impact_constants import booster_cache_dir

    print(f"games: {games}")
    print(f"season file sha256: {sha256(season_file)}")
    print(
        f"xg_model_meta.json sha256: {sha256(booster_cache_dir() / 'xg_model_meta.json')}"
    )
    print(f"rows: pbp {sub.height}, oracle {oracle.height}")
    print(
        f"captured {datetime.date.today()} from sportsdataverse-py {sha} (polars {pl.__version__})"
    )


if __name__ == "__main__":
    main()
