"""Restore the monthly Citi Bike archives and combined 2025 CSV used by this study."""

import csv
from pathlib import Path
import re
from zipfile import BadZipFile, ZipFile
from zlib import error as ZlibError

from citibike_2025.build_citibike_2025 import ARCHIVES, BASE, collate
from download_files import fetch_files

DATA = Path(__file__).resolve().parent


def valid_archive(path):
    try:
        with ZipFile(path) as archive:
            has_csv = any(item.file_size and item.filename.lower().endswith(".csv")
                          for item in archive.infolist())
            return has_csv and archive.testzip() is None
    except (OSError, BadZipFile, EOFError, ZlibError):
        return False


def main():
    # Use the published evaluation window, even if S3 adds more months later.
    test = DATA / "processed_data" / "test_2026" / "archives.csv"
    with test.open(encoding="utf-8-sig", newline="") as stream:
        names = [row["file"] for row in csv.DictReader(stream)]
    if not names or len(set(names)) != len(names) or not all(
        re.fullmatch(r"(JC-)?2026(0[1-9]|1[0-2])-citibike-tripdata(\.csv)?\.zip", name)
        for name in names
    ):
        raise SystemExit(f"Invalid archive list in {test}")

    train = DATA / "citibike_2025"
    raw = train / "raw"
    fetch_files(raw, [BASE + name for _, _, name in ARCHIVES], valid_archive)
    fetch_files(DATA / "citibike_2026" / "raw", [BASE + name for name in names], valid_archive)

    # The R training loader expects one CSV. The test loader reads ZIPs directly.
    combined = train / "citibike_trips_2025.csv"
    newest_archive = max((raw / name).stat().st_mtime_ns for _, _, name in ARCHIVES)
    if (not combined.exists() or not combined.stat().st_size
            or combined.stat().st_mtime_ns < newest_archive):
        collate(raw, combined, train / "archive_manifest.csv")

    # Make the exact published station-day tables available to standalone plots.
    for path in (DATA / "processed_data" / "trips.csv", test.parent / "trips_test.csv"):
        if not path.exists():
            partial = path.with_suffix(".csv.part")
            try:
                with ZipFile(path.with_suffix(".csv.zip")) as archive:
                    partial.write_bytes(archive.read(path.name))
                partial.replace(path)
            finally:
                partial.unlink(missing_ok=True)
    print("Citi Bike data ready.")


if __name__ == "__main__":
    main()
