"""Re-capture the parity fixtures of fastRhockey's NHL and PWHL game tables from sportsdataverse-py.

Covers the shot values and what is read from them, the arena-adjusted shots, the skater, line, team and goalie game
tables, the shift lengths at each shot, the starting goalies and the player projections; and for the PWHL the strength
replay, the shot model, the ratings, WAR, the same tables, the forecasts, the props and the live win probability. Every
input is real: release files, and the goalie boxes sportsdataverse-py keeps in ``tests/fixtures``.

Outputs go to ``tests/testthat/fixtures/hockey_tables/`` (see its README). Run from the fastRhockey checkout::

    export SDV_PY_ROOT="<sportsdataverse-py checkout or export>" SDV_PY_SHA="<its commit>"
    export SDV_NHL_DATA="<folder with the release parquet files, named {tag}_{asset}; the PWHL ones {tag}_{year}>"
    export NHL_XG_MODEL_DIR="<folder with the nhl_xg_models release files>"
    python data-raw/parity_hockey_tables_oracle.py
"""

import datetime as dt
import hashlib
import importlib
import os
import pathlib
import sys
import warnings

import polars as pl
import sklearn.linear_model as linear
from sklearn.linear_model import LogisticRegression

sys.path.insert(0, os.environ["SDV_PY_ROOT"])
import sportsdataverse.nhl as nhl  # noqa: E402
import sportsdataverse.pwhl as pwhl  # noqa: E402

projection = importlib.import_module("sportsdataverse.nhl.nhl_player_projection")
proxy = importlib.import_module("sportsdataverse.pwhl.pwhl_xg_proxy")
contract = importlib.import_module("sportsdataverse.pwhl._impact_contract")
loaders = importlib.import_module("sportsdataverse.pwhl.pwhl_loaders")

PY = pathlib.Path(os.environ["SDV_PY_ROOT"]) / "tests" / "fixtures"
DATA = pathlib.Path(os.environ["SDV_NHL_DATA"])
OUT = pathlib.Path(__file__).resolve().parents[1] / "tests" / "testthat" / "fixtures" / "hockey_tables"
OUT.mkdir(parents=True, exist_ok=True)

SEASON = 2026
# a penalty shot, overtime and a shootout with nets emptied; an overtime with three goalies and one the chart forgot;
# four goalies; a double minor and a match penalty
GAMES = [2025021204, 2025030413, 2025021250, 2025020222]
ARENAS, ARENA_SEASON = ["BOS", "COL", "MIN", "STL"], 2023  # four rinks that disagree
# penalty shots, shootouts, five on three, goalie changes, short-handed goals, shifts never closed, a playoff overtime
PWHL_GAMES = [210, 224, 248, 260, 269, 286, 305, 341]
PWHL_TABLE_GAMES = [260, 269, 341]


def read(name: str) -> pl.DataFrame:
    path = DATA / name
    print(f"{name} sha256 {hashlib.sha256(path.read_bytes()).hexdigest()}")
    return pl.read_parquet(path)


def write(df: pl.DataFrame, name: str) -> None:
    df.write_parquet(OUT / f"{name}.parquet", compression="zstd", compression_level=19)
    print(f"  {name}: {df.height} x {df.width}, {(OUT / f'{name}.parquet').stat().st_size // 1024} KB")


def numbered(df: pl.DataFrame) -> pl.DataFrame:
    """The rows with their place in the frame, for tables without a key."""
    return df.with_row_index("row").with_columns(pl.col("row").cast(pl.Int64))


def nhl_tables() -> None:
    season = read(f"nhl_pbp_full_play_by_play_{SEASON}.parquet")
    rosters = read(f"nhl_rosters_rosters_{SEASON}.parquet")
    keep = [
        "game_id", "event_id", "event_idx", "season", "period", "period_type", "game_seconds", "event_type",
        "secondary_type", "reason", "event_team_abbr", "home_abbr", "away_abbr", "x_fixed", "y_fixed", "home_skaters",
        "away_skaters", "strength_state", "empty_net", "event_player_1_id", "event_player_2_id", "event_player_3_id",
        "event_goalie_id", "event_goalie_name", "home_goalie_id", "away_goalie_id", "home_goalie", "away_goalie",
        "home_goalie_in", "away_goalie_in", "penalty_minutes", "penalty_severity", "ids_on", "ids_off", "xg",
        *[f"{s}_on_{i}_id" for s in ("home", "away") for i in range(1, 8)],
    ]  # fmt: skip
    pbp = season.filter(pl.col("game_id").is_in(GAMES)).select(keep)
    write(pbp, "nhl_pbp")
    on = pl.concat([pbp.select(player_id=c) for c in keep if c.endswith("_id") and "_on_" in c or "player_1" in c])
    seen = pl.concat([on, pbp.select(player_id="home_goalie_id"), pbp.select(player_id="away_goalie_id")])
    named = pl.concat([pbp.select(pl.col(c).str.split(", ")).explode(c).rename({c: "id"}) for c in ("ids_on", "ids_off")])
    seen = pl.concat([seen, named.select(player_id=pl.col("id").cast(pl.Int64, strict=False))]).unique()
    players = rosters.select("player_id", "position_code", "shoots_catches").unique(maintain_order=True)
    players = players.join(seen, on="player_id", how="semi", maintain_order="left")
    write(players, "nhl_players")
    scored = nhl.nhl_shot_quality(pbp, players)
    chances = [c for c in scored.columns if c.startswith("x_") and c != "x_fixed"]
    write(scored.select("game_id", "event_id", "xg", *chances).filter(pl.col("xg").is_not_null()), "nhl_scores")
    write(nhl.nhl_shot_value(pbp, xg_scored=True), "nhl_shots_v1")
    shots = nhl.nhl_shot_value(scored, xg_scored=True)
    write(shots, "nhl_shots")
    write(nhl.nhl_shot_value_summary(shots, ["season", "shooter_id"]), "nhl_sum_shooter")
    write(nhl.nhl_shot_value_summary(shots, ["team_abbr", "strength_state"]), "nhl_sum_team")
    write(nhl.nhl_shooting_talent(shots, players), "nhl_talent")
    write(nhl.nhl_deserve_to_win(shots), "nhl_deserve")
    # a regular of each kind left out of the positions
    skaters = nhl.nhl_skater_games(scored, shots, positions=players)
    busy = skaters.filter(pl.col("situation") == "5v5").sort("ice_time", "player_id", descending=[True, False])
    out = [busy.filter(pl.col("position") == k)["player_id"][0] for k in ("D", "F")]
    print("  left out:", out)
    write(skaters, "nhl_skaters")
    write(nhl.nhl_skater_totals(skaters, ["team_abbr", "situation"]), "nhl_totals")
    write(nhl.nhl_line_games(scored, shots, players.filter(~pl.col("player_id").is_in(out))), "nhl_lines")
    write(nhl.nhl_team_games(scored, shots), "nhl_teams")
    write(nhl.nhl_goalie_games(scored, shots), "nhl_goalies")
    write(nhl.nhl_shot_shift_context(scored, shots, players), "nhl_context")

    arena = read(f"nhl_pbp_full_play_by_play_{ARENA_SEASON}.parquet").filter(
        pl.col("event_type").is_in(["SHOT", "MISSED_SHOT", "GOAL"])
        & (pl.col("home_abbr").is_in(ARENAS) | pl.col("away_abbr").is_in(ARENAS))
    ).select(
        "game_id", "season", "event_id", "event_type", "event_team_abbr", "home_abbr", "away_abbr", "x_fixed", "y_fixed"
    )
    write(arena, "nhl_arena_shots")
    moved = nhl.nhl_arena_adjusted_shots(arena)
    assert (moved["distance"] != moved["arena_adjusted_distance"]).any()
    write(moved.gather_every(12), "nhl_arena")


def nhl_forecasts() -> None:
    box = pl.read_parquet(PY / "nhl_prediction" / "starting_goalies_box_2024_2027.parquet")
    schedule = pl.read_parquet(PY / "nhl_prediction" / "starting_goalies_schedule_2027.parquet")
    write(box, "goalie_box")
    write(schedule, "goalie_schedule")
    write(
        nhl.nhl_starting_goalies(2027, load_goalie_boxscores=lambda s: box, load_schedule=lambda s: schedule),
        "starting_goalies",
    )
    starting = importlib.import_module("sportsdataverse.nhl.nhl_starting_goalies")
    write(starting.starter_inputs(box, schedule, 2027), "starting_goalie_inputs")
    boxes = pl.concat([read(f"nhl_skater_boxscores_skater_box_{y}.parquet") for y in (2024, 2026)], how="diagonal_relaxed")
    sample = boxes["player_id"].drop_nulls().unique().sort().gather_every(9)
    columns = [
        "game_id", "game_date", "season", "team_id", "team_abbrev", "player_id", "player_name", "position", "toi",
        "goals", "assists", "shots_on_goal", "hits", "blocked_shots",
    ]  # fmt: skip
    boxes = boxes.filter(pl.col("player_id").is_in(sample.implode())).select(columns)
    write(boxes, "skater_box")
    births = projection.skater_bios(2024, 2026).filter(pl.col("player_id").is_in(sample.implode()))
    births = births.select("player_id", "birth_date").sort("player_id").slice(1)  # one whose age nobody knows
    write(births, "births")
    write(nhl.nhl_player_projection(2027, boxscores=boxes, births=births), "projection")


def pwhl_tables() -> None:
    def season(tag: str, year: int = SEASON) -> pl.DataFrame:
        return read(f"{tag}_{year}.parquet")

    full = season("pwhl_pbp")
    drop = [c for c in full.columns if c.startswith(("plus_", "minus_", "player_")) and not c.endswith("_id")]
    drop += [c for c in full.columns if c.startswith(("goalie_out_f", "goalie_out_l", "x_coord_", "y_coord_"))]
    drop = [c for c in drop if c not in ("x_coord_fixed", "y_coord_fixed")]
    drop += ["game_winner", "insurance", "player_team_id", "minute_start", "second_start", "scoring_chance", "on_ice_home"]
    pbp = full.filter(pl.col("game_id").is_in(PWHL_GAMES)).drop(*drop, "on_ice_away")
    shifts = season("pwhl_shifts").filter(pl.col("game_id").is_in(PWHL_GAMES))
    shifts = shifts.select("game_id", "player_id", "home", "period", "start_s", "end_s")
    schedule = season("pwhl_schedules").filter(pl.col("game_id").is_in(PWHL_GAMES))
    schedule = schedule.select("game_id", "season", "game_type", "home_team_id", "home_team", "away_team_id", "away_team")
    info = season("pwhl_game_info").filter(pl.col("game_id").is_in(PWHL_GAMES)).select("game_id", "game_date_iso")
    box = season("pwhl_skater_boxscores").filter(pl.col("game_id").is_in(PWHL_GAMES))
    box = box.select("game_id", "team_id", "player_id", "position", "shots", "points")
    rosters = season("pwhl_rosters").select("player_id", "last_name", "position").unique(maintain_order=True)
    rosters = rosters.join(shifts.select("player_id").unique(), on="player_id", how="semi", maintain_order="left")
    for name, df in (("pbp", pbp), ("shifts", shifts), ("schedule", schedule), ("info", info), ("box", box), ("rosters", rosters)):
        write(df, f"pwhl_{name}")

    plays, timeline = contract.replay_strength(pbp)
    write(numbered(plays.select("skaters_home", "skaters_away", "strength_state")), "pwhl_strength")
    write(timeline, "pwhl_timeline")
    write(numbered(contract.pwhl_game_state(pbp)), "pwhl_state")
    write(contract.adapt_pwhl_shifts(shifts, pbp), "pwhl_chart")
    # scikit-learn's fit stops at its tolerance. `exact` is the same model solved to rounding, which the R port solves.
    write(numbered(proxy.pwhl_shot_xg(pbp).select("game_id", "xg")), "pwhl_xg_shipped")
    linear.LogisticRegression = lambda max_iter: LogisticRegression(solver="newton-cholesky", tol=1e-12, max_iter=max_iter)
    model = proxy.fit_pwhl_coord_xg(pbp)
    write(numbered(proxy.pwhl_shot_xg(pbp, model=model)), "pwhl_xg")
    bare = pbp.drop("shot_distance", "shot_angle")
    found = proxy.pwhl_shot_xg(bare, model=proxy.fit_pwhl_coord_xg(bare))
    write(numbered(found.select("game_id", "shot_distance", "shot_angle", "xg")), "pwhl_xg_bare")
    write(pwhl.pwhl_goalie_gsax(pbp, shifts, xg_model=model), "pwhl_gsax")
    write(pwhl.pwhl_skater_rapm(pbp, shifts, xg_model=model), "pwhl_rapm")
    write(pwhl.pwhl_unit_ratings(pbp, shifts, xg_model=model, players=rosters, min_toi=5.0), "pwhl_units")
    write(pwhl.pwhl_special_teams_value(pbp, shifts, xg_model=model), "pwhl_special_teams")
    write(pwhl.pwhl_skater_war(pbp, shifts, xg_model=model), "pwhl_war")
    shots = pwhl.pwhl_shot_value(pbp, xg_model=model)
    write(shots, "pwhl_shots")
    write(pwhl.pwhl_shooting_talent(shots, rosters), "pwhl_talent")
    few = pbp.filter(pl.col("game_id").is_in(PWHL_TABLE_GAMES))
    chart = shifts.filter(pl.col("game_id").is_in(PWHL_TABLE_GAMES))
    write(pwhl.pwhl_skater_games(few, chart, positions=rosters, xg_model=model), "pwhl_skaters")
    write(pwhl.pwhl_line_games(few, chart, rosters, xg_model=model), "pwhl_lines")
    write(pwhl.pwhl_team_games(pbp, shifts, xg_model=model), "pwhl_teams")
    write(pwhl.pwhl_goalie_games(pbp, shifts, xg_model=model), "pwhl_goalies")
    write(pwhl.pwhl_shot_shift_context(pbp, shifts, rosters, xg_model=model), "pwhl_context")

    loaders.load_pwhl_pbp = lambda s: pbp
    loaders.load_pwhl_schedules = lambda s: schedule
    loaders.load_pwhl_game_info = lambda s: info
    loaders.load_pwhl_skater_boxscores = lambda s: box
    cutoff = dt.date(2026, 3, 1)
    now, before = pwhl.pwhl_team_ratings(SEASON), pwhl.pwhl_team_ratings(SEASON, as_of_date=cutoff)
    write(pl.concat([now.with_columns(case=pl.lit("all")), before.with_columns(case=pl.lit("as_of"))]), "pwhl_ratings")
    games = schedule.select(pl.col("game_id").cast(pl.Int64), "home_team", "away_team", neutral_site=pl.lit(False))
    write(pwhl.pwhl_predict_games(games, now), "pwhl_predictions")
    write(pwhl.pwhl_player_props(SEASON), "pwhl_props")
    wp = [pwhl.pwhl_in_game_win_prob(g, 0.55) for _, g in pbp.group_by("game_id", maintain_order=True)]
    write(numbered(pl.concat(wp)), "pwhl_win_prob")
    year = season("pwhl_pbp", 2025).filter(pl.col("event") == "shot").select(pbp.columns)
    arena = year.select([c for c in contract._PBP_SOURCE] + ["game_date", "sec_from_start", "shot_distance", "shot_angle"])
    write(arena, "pwhl_arena_shots")
    # the positions don't depend on the model, so any will do
    flat = proxy.PwhlCoordXGModel(model=None, fallback_rate=0.1)
    needed = {c: pl.lit(None, dtype=year.schema[c]).alias(c) for c in year.columns if c not in arena.columns}
    moved = pwhl.pwhl_arena_adjusted_shots(arena.with_columns(needed.values()), xg_model=flat)
    write(moved.gather_every(5), "pwhl_arena")


if __name__ == "__main__":
    warnings.filterwarnings("default")
    for part in (nhl_tables, nhl_forecasts, pwhl_tables):
        print(part.__name__)
        part()
    import numpy
    import sklearn
    import xgboost

    print(
        f"captured {dt.date.today()} from sportsdataverse-py {os.environ['SDV_PY_SHA']}: polars {pl.__version__}, "
        f"numpy {numpy.__version__}, scikit-learn {sklearn.__version__}, xgboost {xgboost.__version__}"
    )
