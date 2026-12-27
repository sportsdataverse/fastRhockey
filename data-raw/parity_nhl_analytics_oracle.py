"""Re-capture the parity fixtures of fastRhockey's NHL analytics ports from sportsdataverse-py.

Covers ``nhl_shot_features()`` / ``nhl_shot_quality()``, ``nhl_special_teams_value()``, ``nhl_unit_ratings()``,
``nhl_skater_war()`` (and ``nhl_goalie_gsax()`` / ``nhl_skater_rapm()`` on the second shot model), the four microstat
values, the EDGE skating value, the team ratings, the game predictions, the live win probability, the player props and
the goalie saves. Every input is real: release files, and the captures sportsdataverse-py keeps in ``tests/fixtures``.

Outputs go to ``tests/testthat/fixtures/nhl_analytics/`` (see its README). Run from the fastRhockey checkout::

    export SDV_PY_ROOT="<sportsdataverse-py checkout or export>" SDV_PY_SHA="<its commit>"
    export SDV_NHL_DATA="<folder with the release parquet files, named {tag}_{asset}>"
    export NHL_XG_MODEL_DIR="<folder with the nhl_xg_models release files>"
    python data-raw/parity_nhl_analytics_oracle.py
"""

import dataclasses
import datetime as dt
import functools
import hashlib
import json
import os
import pathlib
import shutil
import sys
import warnings

import polars as pl
from sklearn.linear_model import LogisticRegression

sys.path.insert(0, os.environ["SDV_PY_ROOT"])
from sportsdataverse.nhl import nhl_faceoff_value as _  # noqa: F401  (loads the subpackage)
import importlib

mod = lambda name: importlib.import_module(f"sportsdataverse.nhl.{name}")  # noqa: E731
const = mod("nhl_player_impact_constants")
quality, rapm, gsax, war = mod("nhl_shot_quality"), mod("nhl_rapm"), mod("nhl_gsax"), mod("nhl_war")
special, units = mod("nhl_special_teams"), mod("nhl_unit_ratings")
micro, faceoff, penalty = mod("nhl_microstat_constants"), mod("nhl_faceoff_value"), mod("nhl_penalty_value")
assists, zone, edge, web = (
    mod("nhl_expected_assists"),
    mod("nhl_zone_transitions"),
    mod("nhl_edge_value"),
    mod("nhl_microstat_pbp"),
)
ratings_mod, market, props = mod("nhl_team_ratings"), mod("nhl_market"), mod("nhl_player_props")

PY = pathlib.Path(os.environ["SDV_PY_ROOT"]) / "tests" / "fixtures"
DATA = pathlib.Path(os.environ["SDV_NHL_DATA"])
FIX = pathlib.Path(__file__).resolve().parents[1] / "tests" / "testthat" / "fixtures"
OUT = FIX / "nhl_analytics"
OUT.mkdir(parents=True, exist_ok=True)

PBP_SEASON, EARLY_SEASON = 2026, 2023
LAST_DAY = "2025-11-30"  # the ratings and box-score slice: opening night to here
MICRO_GAMES = 60


def read(name: str) -> pl.DataFrame:
    path = DATA / name
    print(f"{name} sha256 {hashlib.sha256(path.read_bytes()).hexdigest()}")
    return pl.read_parquet(path)


def write(df: pl.DataFrame, name: str) -> None:
    df.write_parquet(OUT / f"{name}.parquet", compression="zstd", compression_level=19)
    print(f"  {name}: {df.height} x {df.width}")


def cases(frames: dict[str, pl.DataFrame]) -> pl.DataFrame:
    return pl.concat([f.select(pl.lit(k).alias("case"), pl.all()) for k, f in frames.items()], how="diagonal_relaxed")


def impact() -> None:
    pbp = pl.read_parquet(FIX / "nhl_rapm" / "nhl_rapm_pbp.parquet")
    shifts = pl.read_parquet(FIX / "nhl_rapm" / "nhl_rapm_shifts.parquet")
    games = pbp["game_id"].unique().to_list()
    skaters = pl.concat(
        [pbp.select(pl.col(c).alias("player_id")) for c in pbp.columns if c.endswith("_id") and "player" in c]
        + [
            shifts.select(pl.col(c).str.split(", ").list.eval(pl.element().cast(pl.Int64, strict=False)).explode())
            .to_series()
            .rename("player_id")
            .to_frame()
            for c in ("ids_on", "ids_off")
        ]
    ).unique()
    keep = ["player_id", "full_name", "last_name", "position_code", "shoots_catches"]
    rosters = read(f"nhl_rosters_rosters_{PBP_SEASON}.parquet").select(keep)
    players = rosters.unique(maintain_order=True).join(skaters, on="player_id", how="semi", maintain_order="left")
    write(players, "players")

    # one game of the early model, and the first of the season with a penalty shot
    early = read(f"nhl_pbp_full_play_by_play_{EARLY_SEASON}.parquet")
    early = early.filter(pl.col("game_id") == early["game_id"].min()).sort("event_idx")
    season = read(f"nhl_pbp_full_play_by_play_{PBP_SEASON}.parquet")
    alone = season.filter(
        (pl.col("home_skaters") + pl.col("away_skaters") == 1)
        & (pl.col("period_type") != "SHOOTOUT")
        & pl.col("event_type").is_in(["SHOT", "GOAL", "MISSED_SHOT"])
        & ~pl.col("game_id").is_in(games)
    )
    penalty_shot = season.filter(pl.col("game_id") == alone["game_id"].min()).sort("event_idx")
    need = list(quality._REQUIRED)
    more = pl.concat([early.select(need), penalty_shot.select(need)], how="vertical_relaxed")
    write(more, "shots_more_pbp")

    feats = quality.nhl_shot_features(pl.concat([pbp.select(need), more], how="vertical_relaxed"), players)
    write(feats.sort("game_id", "event_id"), "shot_features")
    scores = ["game_id", "event_id", *quality._SCORES]
    v2 = quality.nhl_shot_quality(pbp, players)
    v2_more = quality.nhl_shot_quality(more, players)
    write(
        pl.concat([v2.select(scores), v2_more.select(scores)], how="vertical_relaxed").filter(
            pl.col("xg").is_not_null()
        ),
        "shot_scores",
    )

    v1 = pl.read_parquet(FIX / "nhl_rapm" / "nhl_rapm_xg.parquet")
    pbp_v1 = pbp.drop("xg").join(v1, on=["game_id", "event_id"], how="left", maintain_order="left")
    given = {"v1": (pbp_v1, {"xg_scored": True, "xg_model": "v1"}), "v2": (pbp, {"players": players})}
    write(cases({k: special.nhl_special_teams_value(p, shifts, **kw) for k, (p, kw) in given.items()}), "special_teams")
    write(cases({k: war.nhl_skater_war(p, shifts, **kw) for k, (p, kw) in given.items()}), "war")
    write(cases({k: gsax.nhl_goalie_gsax(p, shifts, **kw) for k, (p, kw) in given.items()}), "gsax")
    write(rapm.nhl_skater_rapm(pbp, shifts, players=players, strength_states=["5v5"]), "rapm_v2")
    unlisted = players.filter(~pl.col("player_id").is_in(missing_players(players, v2, shifts)))
    lines = functools.partial(units.nhl_unit_ratings, pbp, shifts, min_toi=2.0)
    given_xg = functools.partial(units.nhl_unit_ratings, v2, shifts, min_toi=2.0, xg_scored=True)
    with warnings.catch_warnings(record=True) as seen:
        warnings.simplefilter("always")
        out = {
            "line": lines(players=players),
            "pair": lines(players=players, unit_type="defense_pair"),
            "line_all": lines(players=players, strength_states=None),
            # given the shots as scored with every player, so only the units change
            "any_two": given_xg(unit_type="defense_pair", min_toi=8.0),
            "unlisted": given_xg(players=unlisted),
        }
    print("  unit warnings:", [str(w.message)[:160] for w in seen])
    write(cases(out), "units")
    write(players.join(unlisted, on="player_id", how="anti").select("player_id").unique().sort("player_id"), "unlisted")
    rates = {
        k: {
            f.name: getattr(const.get_constants("nhl", k), f.name)
            for f in dataclasses.fields(const.ImpactConfig)
            if f.name.startswith(("goals", "replacement", "league", "penalty", "faceoff", "rapm"))
        }
        for k in ("v1", "v2")
    }
    (OUT / "impact_constants.json").write_text(json.dumps(rates, indent=1) + "\n")

    wp = {
        f"{g}_{p}": market.nhl_in_game_win_prob(pbp.filter(pl.col("game_id") == g), pregame_home_prob=p)
        for g, p in ((2025020006, 0.55), (2025020008, 0.42))
    }
    write(cases(wp), "win_prob")


def missing_players(players: pl.DataFrame, scored: pl.DataFrame, shifts: pl.DataFrame) -> list[int]:
    """A defender and a forward with regular 5v5 time, to leave out of the rosters."""
    stints = rapm.build_stints(shifts, scored).filter(pl.col("strength_state") == "5v5")
    toi = (
        pl.concat([stints.select("duration", ids=c) for c in ("home_ids", "away_ids")])
        .explode("ids", empty_as_null=True)
        .group_by(player_id="ids")
        .agg(pl.col("duration").sum())
    )
    ranked = players.unique("player_id").join(toi, on="player_id").sort(["duration", "player_id"], descending=[True, False])
    return [ranked.filter(pl.col("position_code") == p)["player_id"][0] for p in ("D", "C")]


def microstats() -> None:
    shutil.copy(PY / "nhl_microstat" / "web_pbp_2023020001.json", OUT / "web_pbp_2023020001.json")
    payload = json.loads((OUT / "web_pbp_2023020001.json").read_text(encoding="utf-8"))
    write(web.nhl_web_pbp_to_microstat(payload), "microstat_pbp")
    corpus = pl.read_parquet(PY / "nhl_microstat" / "pbp_2024_slice.parquet")
    pbp = corpus.filter(pl.col("game_id").is_in(sorted(corpus["game_id"].unique().to_list())[:MICRO_GAMES]))
    write(pbp, "microstat_games")
    write(penalty.nhl_penalty_value(pbp), "penalty_value")
    write(zone.nhl_zone_transitions(pbp), "zone_transitions")
    write(zone.infer_zone_transitions(pbp), "zone_events")
    # The logistic fits stop at scikit-learn's tolerance. `exact` is the same model solved to rounding, which is what
    # the R port solves.
    exact = functools.partial(LogisticRegression, solver="newton-cholesky", tol=1e-12)
    out: dict[str, dict[str, pl.DataFrame]] = {"faceoff": {}, "assists": {}}
    for case in ("shipped", "exact"):
        if case == "exact":
            faceoff.LogisticRegression = micro.LogisticRegression = exact
        out["faceoff"][case] = faceoff.nhl_faceoff_value(pbp)
        out["assists"][case] = assists.nhl_expected_assists(pbp)
    write(cases(out["faceoff"]), "faceoff_value")
    write(cases(out["assists"]), "expected_assists")
    detail = pl.read_parquet(PY / "nhl_microstat" / "edge_skater_detail_sample.parquet")
    write(detail, "edge_detail")
    score = functools.partial(edge.nhl_edge_skating_value, season=2024, detail_frames=detail)
    write(
        cases(
            {
                "zscore": score(),
                "percentile": score(method="percentile"),
                "zscore_zone": score(include_zone_balance=True),
                "percentile_zone": score(method="percentile", include_zone_balance=True),
            }
        ),
        "edge_value",
    )


def prediction() -> None:
    schedule = read(f"nhl_schedules_nhl_schedule_{PBP_SEASON}.parquet").select(
        "game_id", "game_type", "game_date", "home_team_abbr", "away_team_abbr", "home_score", "away_score", "season"
    )
    write(schedule, "schedule")
    season = schedule.filter((pl.col("game_type") == "R") & (pl.col("game_date") <= LAST_DAY))["game_id"].to_list()
    cols = ["game_id", "event_type", "event_team_abbr", "home_abbr", "away_abbr", "home_skaters", "away_skaters"]
    pbp = (
        read(f"nhl_pbp_full_play_by_play_{PBP_SEASON}.parquet")
        .filter(pl.col("game_id").is_in(season) & pl.col("xg").is_not_null())
        .select(*cols, "home_goalie_in", "away_goalie_in", "xg")
    )
    write(pbp, "ratings_pbp")
    rate = functools.partial(ratings_mod.nhl_team_ratings, PBP_SEASON, pbp=pbp, schedule=schedule)
    cutoff = dt.date(2025, 11, 15)
    now, before = rate(), rate(as_of_date=cutoff)
    write(cases({"all": now, "as_of": before}), "team_ratings")
    dates = [dt.date(2025, 10, 7), dt.date(2025, 10, 20), dt.date(2025, 11, 15), dt.date(2025, 12, 1)]
    history = functools.partial(ratings_mod.nhl_team_ratings_history, PBP_SEASON, pbp=pbp, schedule=schedule)
    write(history(as_of_dates=dates), "ratings_history")
    write(history().group_by("as_of_date").agg(pl.len(), pl.col("adj_xg_net").sum()).sort("as_of_date"), "ratings_dates")

    games = schedule.filter((pl.col("game_type") == "R") & (pl.col("game_date") >= "2025-11-15")).filter(
        pl.col("game_date") <= "2025-11-17"
    )
    games = games.sort("game_id").select(
        "game_id", home_team="home_team_abbr", away_team="away_team_abbr", neutral_site=pl.lit(False)
    )
    unrated = before.filter(pl.col("team") != games["home_team"][0])  # a team with no rating
    preds = {
        "nhl": market.nhl_predict_games(games, before),
        "neutral": market.nhl_predict_games(games.with_columns(neutral_site=pl.lit(True)), before),
        "unrated": market.nhl_predict_games(games, unrated),
        "pwhl_constants": market.nhl_predict_games(games, before, league="pwhl"),
    }
    write(cases(preds), "predictions")
    write(market.nhl_score_distribution(preds["nhl"], top_n=12), "score_distribution")
    write(market.nhl_total_goals_distribution(preds["nhl"]), "total_distribution")

    def box(kind: str, keep: list[str]) -> pl.DataFrame:
        full = read(f"nhl_{kind}_boxscores_{kind}_box_{PBP_SEASON}.parquet")
        return full.filter(pl.col("game_id").is_in(season)).select(keep)

    skaters = box(
        "skater",
        ["game_id", "season", "game_date", "team_abbrev", "player_id", "position", "shots_on_goal", "points"],
    ).filter(pl.col("team_abbrev").is_not_null())
    skaters = skaters.filter(pl.col("game_date") <= "2025-11-09")
    write(skaters, "skater_box")
    as_of = functools.partial(
        props.nhl_player_props, PBP_SEASON, load_skater_boxscores=lambda s: skaters, team_ratings=lambda s, **kw: before
    )
    write(cases({"all": as_of(), "as_of": as_of(as_of_date=dt.date(2025, 10, 20), stats=("points",))}), "player_props")

    goalies = box(
        "goalie",
        ["game_id", "season", "game_date", "home_away", "team_abbrev", "player_id", "starter", "shots_against", "saves"],
    )
    write(goalies, "goalie_box")
    saves = functools.partial(props.nhl_goalie_saves, PBP_SEASON, load_goalie_boxscores=lambda s: goalies)
    last = goalies.filter((pl.col("game_date") == goalies["game_date"].max()) & (pl.col("starter") == True))  # noqa: E712
    starters = last.select("game_id", "game_date", team="team_abbrev", is_home=pl.col("home_away") == "home", player_id="player_id")
    write(starters, "starters")
    write(cases({"box": saves(), "wide": saves(coverage=0.95), "starters": saves(starters=starters)}), "goalie_saves")


if __name__ == "__main__":
    warnings.filterwarnings("default")
    for part in (impact, microstats, prediction):
        print(part.__name__)
        part()
    import numpy
    import sklearn
    import xgboost

    print(
        f"captured {dt.date.today()} from sportsdataverse-py {os.environ['SDV_PY_SHA']}: polars {pl.__version__}, "
        f"numpy {numpy.__version__}, scikit-learn {sklearn.__version__}, xgboost {xgboost.__version__}"
    )
