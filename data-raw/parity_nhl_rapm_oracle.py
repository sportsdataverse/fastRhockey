"""Re-capture fastRhockey's ``nhl_build_stints()`` / ``nhl_skater_rapm()`` parity oracle from sdv-py.

The input is seven real 2025-26 games from the ``load_nhl_pbp_full`` / ``load_nhl_shifts`` season files
(``play_by_play_2026.parquet``, ``shifts_2026.parquet``), picked by rule in ``pick_games()``:

* a shootout, an overtime game, a mid-game goalie change, an empty-net goal and a Montreal game (its shift-chart name
  carries an accent), each the earliest such regular-season game, plus Edmonton games until there are six, so the
  cross-validation has five folds of whole games.
* ``TWO_GOALIES_ON_CHART``, a game whose chart has a goalie on the ice other than the one the events name.

Outputs, in ``tests/testthat/fixtures/nhl_rapm/``:

* ``nhl_rapm_pbp.parquet`` and ``nhl_rapm_shifts.parquet``: the input rows, every column.
* ``nhl_rapm_xg.parquet``: ``game_id``, ``event_id``, ``xg`` from sdv-py ``nhl_xg()`` on that input.
* ``nhl_rapm_stints_oracle.parquet``: sdv-py ``build_stints()`` on the scored input.
* ``nhl_rapm_oracle.parquet``: sdv-py ``nhl_skater_rapm()`` with ``case`` ``cv`` (lambda chosen by cross-validation),
  ``lam100`` (``lam=100``), ``ev`` (``strength_states=["5v5"]``, cross-validated) and ``as_of`` (``as_of=2400``,
  ``lam=100``).
* ``nhl_rapm_lambda.parquet``: the lambda the cross-validation picked for ``cv`` and ``ev``.

Run from the fastRhockey checkout. In bash::

    export SDV_PY_ROOT="<sdv-py checkout>"
    export SDV_RAPM_DATA="<folder holding pbp/parquet and shifts/parquet>"
    "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/parity_nhl_rapm_oracle.py
"""

import datetime
import hashlib
import os
import pathlib
import subprocess
import sys

SDV_PY = os.environ["SDV_PY_ROOT"]
DATA = pathlib.Path(os.environ["SDV_RAPM_DATA"])
sys.path.insert(0, SDV_PY)
import numpy as np  # noqa: E402
import polars as pl  # noqa: E402
from sportsdataverse.nhl import nhl_rapm  # noqa: E402
from sportsdataverse.nhl.nhl_player_impact_constants import (
    booster_cache_dir,
    get_constants,
)  # noqa: E402
from sportsdataverse.nhl.nhl_xg import nhl_xg  # noqa: E402

OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "nhl_rapm"
)
OUT.mkdir(parents=True, exist_ok=True)
N_GAMES = 6
EV_STATES = ["5v5"]
# The first 2025-26 game where the chart keeps a goalie on the ice that the interval's events do not name: only the rule
# that takes every goalie of the game out of the skaters handles it.
TWO_GOALIES_ON_CHART = 2025020053


def sha256(path: pathlib.Path) -> str:
    """Hex sha256 of a file."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def pick_games(pbp: pl.DataFrame) -> list[int]:
    """Pick the games by rule, deterministically (smallest game_id per rule)."""
    reg = pbp.filter(pl.col("game_id") < 2025030000)
    montreal = reg.filter(pl.any_horizontal(pl.col("home_abbr", "away_abbr") == "MTL"))["game_id"].min()
    shootout = reg.filter(pl.col("period_type") == "SHOOTOUT")["game_id"].min()
    overtime = reg.filter(
        (pl.col("period_type") == "OVERTIME")
        & ~pl.col("game_id").is_in(
            reg.filter(pl.col("period_type") == "SHOOTOUT")["game_id"]
            .unique()
            .to_list()
        )
    )["game_id"].min()
    two_goalies = (
        reg.group_by("game_id")
        .agg(
            h=pl.col("home_goalie_id").drop_nulls().n_unique(),
            a=pl.col("away_goalie_id").drop_nulls().n_unique(),
        )
        .filter((pl.col("h") > 1) | (pl.col("a") > 1))["game_id"]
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
    picked = sorted({int(g) for g in (shootout, overtime, two_goalies, en_goal, montreal)})
    edm = (
        reg.filter(
            ((pl.col("home_abbr") == "EDM") | (pl.col("away_abbr") == "EDM"))
            & ~pl.col("game_id").is_in(picked)
        )["game_id"]
        .unique()
        .sort()
        .to_list()
    )
    return sorted({*picked, *edm[: N_GAMES - len(picked)], TWO_GOALIES_ON_CHART})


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
    pbp_file = DATA / "pbp" / "parquet" / "play_by_play_2026.parquet"
    shifts_file = DATA / "shifts" / "parquet" / "shifts_2026.parquet"
    pbp_all = pl.read_parquet(pbp_file)
    games = pick_games(pbp_all)
    pbp = pbp_all.filter(pl.col("game_id").is_in(games)).sort("game_id", "event_idx")
    shifts = pl.read_parquet(shifts_file).filter(pl.col("game_id").is_in(games))

    scored = nhl_xg(pbp)
    stints = nhl_rapm.build_stints(shifts, scored)

    # The lambda the cross-validation picks, for the record (nhl_skater_rapm does not return it).
    grid = get_constants("nhl").rapm_lambda_grid
    lam_rows = []
    for case, states in (("cv", None), ("ev", EV_STATES)):
        st = (
            stints
            if states is None
            else stints.filter(pl.col("strength_state").is_in(states))
        )
        X, y, w, _ = nhl_rapm.build_design(st)
        lam = nhl_rapm._cv_select_lambda(
            X, y, w, grid, groups=nhl_rapm._design_groups(st)
        )
        lam_rows.append({"case": case, "lam": float(lam)})

    cases = {
        "cv": {},
        "lam100": {"lam": 100.0},
        "ev": {"strength_states": EV_STATES},
        "as_of": {"as_of": 2400, "lam": 100.0},
    }
    oracle = pl.concat(
        [
            nhl_rapm.nhl_skater_rapm(pbp, shifts, **kw)
            .with_columns(case=pl.lit(case))
            .select("case", pl.all().exclude("case"))
            for case, kw in cases.items()
        ]
    )

    pbp.write_parquet(OUT / "nhl_rapm_pbp.parquet")
    shifts.write_parquet(OUT / "nhl_rapm_shifts.parquet")
    scored.select("game_id", "event_id", "xg").write_parquet(
        OUT / "nhl_rapm_xg.parquet"
    )
    stints.write_parquet(OUT / "nhl_rapm_stints_oracle.parquet")
    oracle.write_parquet(OUT / "nhl_rapm_oracle.parquet")
    pl.DataFrame(lam_rows).write_parquet(OUT / "nhl_rapm_lambda.parquet")

    sha = subprocess.run(
        ["git", "-C", SDV_PY, "rev-parse", "--short=11", "HEAD"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.strip()
    print(f"games: {games}")
    print(f"pbp sha256: {sha256(pbp_file)}")
    print(f"shifts sha256: {sha256(shifts_file)}")
    print(
        f"xg_model_meta.json sha256: {sha256(booster_cache_dir() / 'xg_model_meta.json')}"
    )
    print(
        f"rows: pbp {pbp.height}, shifts {shifts.height}, stints {stints.height}, oracle {oracle.height}"
    )
    print(f"lambda: {lam_rows}")
    print(f"numpy {np.__version__}")
    print(
        f"captured {datetime.date.today()} from sportsdataverse-py {sha} (polars {pl.__version__})"
    )


if __name__ == "__main__":
    main()
