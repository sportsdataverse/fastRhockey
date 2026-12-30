"""Record the fixtures behind ``test-analytics_loaders.R`` from the published analytics releases.

Each fixture is the first three and last two rows of one season file of a sportsdataverse-data tag (the first rows of a
pregame table are the season's earliest games, some with NA predictions). ``nhl_unit_ratings`` also gets two defense
pairs of its first team, to show that a unit is compared with its team's units of the same type. The script reads the
release's ``.parquet``, checks it against the sha256 in the tag's ``{tag}_manifest.json``, and writes the rows as
``.rds`` with sportsdataverse-py's own ``write_rds()``, the writer behind the published ``.rds`` files, so the R test
reads the column types the release carries. ``manifests.csv`` gets a row per tag, from the manifest.

``pwhl_special_teams_value`` has no release yet: its fixture is from a dry run of 2026-11-30, and the script keeps the
file and its row in ``manifests.csv``. Add the tag to ``TAGS`` once it is published.

Run from the fastRhockey checkout (needs the network)::

    export SDV_PY_ROOT="<sdv-py checkout>"
    "$SDV_PY_ROOT/.venv/bin/python" data-raw/analytics_loader_fixtures.py [tag ...]

Name tags to record only those; the other fixtures and their rows in ``manifests.csv`` stay as they are.
"""

import hashlib
import io
import json
import os
import pathlib
import sys
import urllib.request

sys.path.insert(0, os.environ["SDV_PY_ROOT"])
import polars as pl  # noqa: E402
from sportsdataverse._rds import write_rds  # noqa: E402

OUT = pathlib.Path(__file__).resolve().parents[1] / "tests/testthat/fixtures/analytics_loaders"
RELEASES = "https://github.com/sportsdataverse/sportsdataverse-data/releases/download"
TAGS = {
    "nhl_goalie_gsax": 2024,
    "nhl_special_teams_value": 2024,
    "nhl_team_ratings": 2024,
    "nhl_game_predictions": 2024,
    "nhl_score_distribution": 2024,
    "nhl_total_goals_distribution": 2024,
    "nhl_skater_rapm": 2024,
    "nhl_unit_ratings": 2024,
    "nhl_skater_war": 2024,
    "nhl_player_props": 2024,
    "pwhl_team_ratings": 2025,
    "pwhl_game_predictions": 2025,
    "pwhl_upcoming_predictions": 2027,
}


def download(tag: str, name: str) -> bytes:
    with urllib.request.urlopen(f"{RELEASES}/{tag}/{name}", timeout=120) as response:
        return response.read()


def main() -> None:
    tags = {tag: TAGS[tag] for tag in sys.argv[1:] or TAGS}
    kept = pl.read_csv(OUT / "manifests.csv").filter(~pl.col("tag").is_in(list(tags)))
    rows, samples = [], {}
    for tag, season in tags.items():
        manifest = json.loads(download(tag, f"{tag}_manifest.json"))
        info = manifest["seasons"][str(season)]
        name = f"{tag}_{season}.parquet"
        raw = download(tag, name)
        if hashlib.sha256(raw).hexdigest() != info["files"][name]:
            raise ValueError(f"{name} is not the file its manifest names")
        full = pl.read_parquet(io.BytesIO(raw))
        picked = [full.head(3), full.tail(2)]
        if tag == "nhl_unit_ratings":
            same_team = (pl.col("team") == full["team"][0]) & (pl.col("unit_type") == "defense_pair")
            picked.append(full.filter(same_team).head(2))
        samples[f"{tag}_{season}.rds"] = pl.concat(picked)
        rows.append(
            {
                "tag": tag,
                "season": season,
                "rows_in_season": info["rows"],
                "source": manifest["source"],
                "producer": manifest["producer"],
                "parquet_sha256": info["files"][name],
                "built_at": info["built_at"],
            }
        )
        print(f"{tag} {season}: {full.width} columns, {info['rows']} rows in the season file")
    # nothing is replaced until every download has passed, so the files always match manifests.csv
    for name, sample in samples.items():
        write_rds(sample, OUT / name)
    pl.concat([pl.DataFrame(rows), kept]).write_csv(OUT / "manifests.csv")


if __name__ == "__main__":
    main()
