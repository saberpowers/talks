import csv
from pathlib import Path

with open("links/links.csv") as file:
    for row in csv.DictReader(file):
        directory = Path("_site") / row["slug"]
        directory.mkdir(parents=True, exist_ok=True)
        (directory / "index.html").write_text(
            '<meta http-equiv="refresh" '
            f'content="0;url=https://saberpowers.com/{row["url"]}">'
        )