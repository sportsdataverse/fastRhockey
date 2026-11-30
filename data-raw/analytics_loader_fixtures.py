"""Record the fixtures behind ``test-analytics_loaders.R`` from the producers' dry-run builds.

The analytics release tags (``nhl_goalie_gsax``, ``nhl_team_ratings``, ...) were built but not yet published when the
loaders were written, so the fixtures come from the producers' one-season dry runs: each tag's
``{tag}_{season}.parquet`` and ``{tag}_manifest.json`` under ``$SDV_ANALYTICS_DRYRUN/{tag}/``. The script keeps the
first three and last two rows of each season file (the first rows of a pregame table are the season's
earliest games, often with NA predictions) and writes them as ``.rds`` with sportsdataverse-py's own ``write_rds()``, the
writer the producers use for the published ``.rds`` assets, so the R test reads the same column types the release
will carry. It also writes ``manifests.csv``: the tag, season, the full season file's row count, the
sportsdataverse-py and producer commits, the parquet's sha256 and the build time, from each manifest.

Run from the fastRhockey checkout. In bash::

    export SDV_PY_ROOT="<sdv-py checkout>"
    export SDV_ANALYTICS_DRYRUN="<the dry-run folder>"
    "$SDV_PY_ROOT/.venv/Scripts/python.exe" data-raw/analytics_loader_fixtures.py
"""

import json
import os
import pathlib
import sys

SDV_PY = os.environ["SDV_PY_ROOT"]
DRY = pathlib.Path(os.environ["SDV_ANALYTICS_DRYRUN"])
sys.path.insert(0, SDV_PY)
import polars as pl  # noqa: E402
from sportsdataverse._rds import write_rds  # noqa: E402

OUT = (
    pathlib.Path(__file__).resolve().parents[1]
    / "tests"
    / "testthat"
    / "fixtures"
    / "analytics_loaders"
)
OUT.mkdir(parents=True, exist_ok=True)
TAGS = (
    "nhl_goalie_gsax",
    "nhl_team_ratings",
    "nhl_game_predictions",
    "nhl_score_distribution",
    "nhl_total_goals_distribution",
    "pwhl_special_teams_value",
    "pwhl_team_ratings",
    "pwhl_game_predictions",
)


def main() -> None:
    rows = []
    for tag in TAGS:
        manifest = json.loads(
            (DRY / tag / f"{tag}_manifest.json").read_text(encoding="utf-8")
        )
        for season, info in sorted(manifest["seasons"].items()):
            src = DRY / tag / f"{tag}_{season}.parquet"
            full = pl.read_parquet(src)
            df = pl.concat([full.head(3), full.tail(2)])
            write_rds(df, OUT / f"{tag}_{season}.rds")
            rows.append(
                {
                    "tag": tag,
                    "season": int(season),
                    "rows_in_season": info["rows"],
                    "source": manifest["source"],
                    "producer": manifest["producer"],
                    "parquet_sha256": info["files"][f"{tag}_{season}.parquet"],
                    "built_at": info["built_at"],
                }
            )
            print(
                f"{tag} {season}: {df.width} columns, {info['rows']} rows in the season file"
            )
    pl.DataFrame(rows).write_csv(OUT / "manifests.csv")


if __name__ == "__main__":
    main()
