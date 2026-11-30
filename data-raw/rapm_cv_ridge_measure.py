"""Measure, on a real season, (1) row-level RNG CV folds vs game-grouped folds and (2) cg vs exact ridge solve."""

import sys
import time

sys.path.insert(0, sys.argv[1])
import numpy as np
import polars as pl
import scipy.sparse as sp
from scipy.sparse.linalg import cg, spsolve

from sportsdataverse.nhl.nhl_player_impact_constants import get_constants
from sportsdataverse.nhl.nhl_rapm import build_design, build_stints
from sportsdataverse.nhl.nhl_xg import nhl_xg

DATA = sys.argv[2]
SEASON = sys.argv[3]
GRID = get_constants("nhl").rapm_lambda_grid


def ridge_cg(X, y, w, lam):
    W = sp.diags(w)
    A = (X.T @ W @ X).tocsc() + lam * sp.identity(X.shape[1], format="csc")
    b = X.T @ (w * y)
    beta, info = cg(A, b, atol=1e-08, maxiter=10000)
    return beta


def ridge_exact(X, y, w, lam):
    W = sp.diags(w)
    A = (X.T @ W @ X).tocsc() + lam * sp.identity(X.shape[1], format="csc")
    b = X.T @ (w * y)
    return spsolve(A, b)


def cv(X, y, w, folds, solver):
    best = (GRID[0], np.inf)
    k = len(folds)
    out = {}
    for lam in GRID:
        num = den = 0.0
        for i in range(k):
            te = folds[i]
            tr = np.concatenate([folds[j] for j in range(k) if j != i])
            beta = solver(X[tr], y[tr], w[tr], lam)
            r2 = (y[te] - X[te] @ beta) ** 2
            num += float(np.sum(r2 * w[te]))
            den += float(np.sum(w[te]))
        mse = num / den
        out[lam] = mse
        if mse < best[1]:
            best = (lam, mse)
    return best[0], out




def _chunk(args):
    sys.path.insert(0, args[0])
    from sportsdataverse.nhl.nhl_rapm import build_stints as bs
    sh = pl.read_parquet(args[1])
    sc = pl.read_parquet(args[2])
    return bs(sh.filter(pl.col("game_id").is_in(args[3])), sc.filter(pl.col("game_id").is_in(args[3])))


if __name__ == "__main__":
    from concurrent.futures import ProcessPoolExecutor
    import os
    t0 = time.time()
    stints_file = f"{os.path.dirname(__file__)}/season_stints_{SEASON}.parquet"
    if os.path.exists(stints_file):
        stints = pl.read_parquet(stints_file)
    else:
        pbp = pl.read_parquet(f"{DATA}/pbp/parquet/play_by_play_{SEASON}.parquet")
        scored = nhl_xg(pbp)
        scored_file = f"{os.path.dirname(__file__)}/season_scored_{SEASON}.parquet"
        scored.write_parquet(scored_file)
        shifts_file = f"{DATA}/shifts/parquet/shifts_{SEASON}.parquet"
        games = scored["game_id"].unique().sort().to_list()
        chunks = [games[i::6] for i in range(6)]
        with ProcessPoolExecutor(6) as ex:
            parts = list(ex.map(_chunk, [(sys.argv[1], shifts_file, scored_file, c) for c in chunks]))
        stints = pl.concat(parts).sort("game_id", "start_s")
        stints.write_parquet(stints_file)
    print(f"stints {stints.height} built in {time.time() - t0:.0f}s", flush=True)
    X, y, w, players = build_design(stints)
    n = len(players)
    print(f"design {X.shape}, players {n}", flush=True)

    kept = stints.filter(pl.col("duration") > 0)
    groups = np.repeat(kept["game_id"].to_numpy(), 2)
    assert len(groups) == len(y)

    # old folds: row-level RNG permutation
    rng = np.random.default_rng(0)
    old_folds = np.array_split(rng.permutation(len(y)), 5)
    # new folds: fold = (dense rank of game_id - 1) mod 5
    rank = pl.Series(groups).rank("dense").to_numpy().astype(np.int64) - 1
    fold_of = rank % 5
    new_folds = [np.flatnonzero(fold_of == f) for f in range(5)]

    for lam in GRID:
        t = time.time()
        b_cg = ridge_cg(X, y, w, lam)
        t_cg = time.time() - t
        t = time.time()
        b_ex = ridge_exact(X, y, w, lam)
        t_ex = time.time() - t
        d = np.abs(b_cg - b_ex)
        print(
            f"lam {lam}: cg {t_cg:.2f}s exact {t_ex:.2f}s | max|diff| {d.max():.3e} "
            f"rel {d.max() / np.abs(b_ex).max():.3e} | median|diff| {np.median(d):.3e}",
            flush=True,
        )

    old_lam, old_mse = cv(X, y, w, old_folds, ridge_cg)
    new_lam, new_mse = cv(X, y, w, new_folds, ridge_exact)
    print(f"old CV (row RNG folds, cg): lam {old_lam}, mse {old_mse}", flush=True)
    print(f"new CV (game folds, exact): lam {new_lam}, mse {new_mse}", flush=True)
    mid_lam, _ = cv(X, y, w, new_folds, ridge_cg)
    print(f"game folds with cg: lam {mid_lam}", flush=True)


    def table(beta):
        return pl.DataFrame(
            {"player_id": players, "off": beta[:n], "def": -beta[n : 2 * n]}
        ).with_columns(rapm=pl.col("off") + pl.col("def"))


    old = table(ridge_cg(X, y, w, old_lam))
    new = table(ridge_exact(X, y, w, new_lam))
    j = old.join(new, on="player_id", suffix="_new").sort("rapm", descending=True).head(20)
    j = j.with_columns(
        shift=pl.col("rapm_new") - pl.col("rapm"),
        rank_new=pl.col("player_id").replace_strict(
            dict(
                zip(
                    new.sort("rapm", descending=True)["player_id"].to_list(),
                    range(1, n + 1),
                )
            )
        ),
    )
    pl.Config.set_tbl_rows(25)
    print(j.select("player_id", "rapm", "rapm_new", "shift", "rank_new"))
    print(f"top-20 max |shift| {j['shift'].abs().max():.4f}; total {time.time() - t0:.0f}s")
