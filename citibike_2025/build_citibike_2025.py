"""Collate the official January-December 2025 NYC and Jersey City ZIPs."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
import io
from pathlib import Path, PurePosixPath
import shutil
import subprocess
from zipfile import BadZipFile, ZipFile

ROOT = Path(__file__).resolve().parent
BASE = "https://s3.amazonaws.com/tripdata/"
FIELDS = (
    "ride_id", "rideable_type", "started_at", "ended_at",
    "start_station_name", "start_station_id", "end_station_name", "end_station_id",
    "start_lat", "start_lng", "end_lat", "end_lng", "member_casual",
)
ARCHIVES = [
    (
        system,
        f"2025-{month:02}",
        f"{'JC-' if system == 'JC' else ''}2025{month:02}-citibike-tripdata"
        f"{'.csv' if system == 'JC' and month != 10 else ''}.zip",
    )
    for month in range(1, 13)
    for system in ("NYC", "JC")
]


def has_zip_directory(path):
    try:
        with ZipFile(path) as archive:
            return bool(archive.infolist())
    except (FileNotFoundError, BadZipFile):
        return False


def import_archives(source, raw):
    for _, _, name in ARCHIVES:
        destination = raw / name
        if has_zip_directory(destination):
            continue
        prefix = name.removesuffix(".zip")
        for candidate in [source / name, *source.glob(f"{prefix} (*).zip")]:
            if has_zip_directory(candidate):
                partial = destination.with_suffix(".zip.part")
                shutil.copyfile(candidate, partial)
                partial.replace(destination)
                print(f"Copied {name}", flush=True)
                break


def download_archives(raw):
    def download(name):
        destination = raw / name
        if has_zip_directory(destination):
            return
        partial = destination.with_suffix(".zip.part")
        subprocess.run([
            "curl", "--fail", "--location", "--retry", "3", "--silent", "--show-error",
            "--connect-timeout", "20", "--output", str(partial), BASE + name,
        ], check=True)
        if not has_zip_directory(partial):
            raise ValueError(f"Invalid ZIP returned for {name}")
        partial.replace(destination)
        print(f"Downloaded {name}", flush=True)

    with ThreadPoolExecutor(max_workers=4) as pool:
        list(pool.map(download, (name for _, _, name in ARCHIVES)))


def collate(raw, output, manifest):
    missing = [name for _, _, name in ARCHIVES if not has_zip_directory(raw / name)]
    if missing:
        raise SystemExit("Missing or incomplete archives:\n" + "\n".join(missing))

    temp_output = output.with_suffix(".csv.part")
    temp_manifest = manifest.with_suffix(".csv.part")
    total = 0
    try:
        with temp_output.open("w", encoding="utf-8", newline="", buffering=1024**2) as out, \
                temp_manifest.open("w", encoding="utf-8", newline="") as audit:
            writer = csv.writer(out)
            writer.writerow((*FIELDS, "source_system", "source_month"))
            receipt = csv.writer(audit)
            receipt.writerow(("source_system", "source_month", "archive_name", "source_url",
                              "archive_bytes", "csv_parts", "rows", "min_started_at",
                              "max_started_at", "starts_outside_archive_month"))

            for system, month, name in ARCHIVES:
                rows = outside = 0
                earliest, latest = None, None
                path = raw / name
                with ZipFile(path) as archive:
                    parts = sorted((
                        item for item in archive.infolist()
                        if item.filename.lower().endswith(".csv")
                        and not any(bit.startswith((".", "__MACOSX"))
                                    for bit in PurePosixPath(item.filename).parts)
                    ), key=lambda item: item.filename)
                    if not parts:
                        raise ValueError(f"No trip CSVs in {name}")
                    for part in parts:
                        with archive.open(part) as zipped, io.TextIOWrapper(
                            io.BufferedReader(zipped, buffer_size=1024**2),
                            encoding="utf-8-sig", newline=""
                        ) as stream:
                            reader = csv.reader(stream, strict=True)
                            header = next(reader, None)
                            if header is None or sorted(header) != sorted(FIELDS):
                                raise ValueError(f"Unexpected header in {name}/{part.filename}: {header}")
                            same_order = tuple(header) == FIELDS
                            order = [header.index(field) for field in FIELDS]
                            for row in reader:
                                if not row:
                                    continue
                                if len(row) != len(FIELDS):
                                    raise ValueError(f"Invalid row near line {reader.line_num} "
                                                     f"in {name}/{part.filename}")
                                if not same_order:
                                    row = [row[index] for index in order]
                                started = row[2]
                                if not started.startswith(month + "-"):
                                    outside += 1
                                if earliest is None or started < earliest:
                                    earliest = started
                                if latest is None or started > latest:
                                    latest = started
                                row.extend((system, month))
                                writer.writerow(row)
                                rows += 1
                if not rows:
                    raise ValueError(f"No trips in {name}")
                receipt.writerow((system, month, name, BASE + name, path.stat().st_size,
                                  len(parts), rows, earliest, latest, outside))
                total += rows
                print(f"{system} {month}: {rows:,} rows across {len(parts)} CSV part(s)", flush=True)
        temp_output.replace(output)
        temp_manifest.replace(manifest)
    finally:
        temp_output.unlink(missing_ok=True)
        temp_manifest.unlink(missing_ok=True)
    print(f"Wrote {total:,} rows to {output}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--import-from", type=Path, help="Copy matching browser downloads into raw/")
    parser.add_argument("--download", action="store_true", help="Fetch any missing archive using curl")
    parser.add_argument("--import-only", action="store_true", help="Do not start collation")
    args = parser.parse_args()
    raw = ROOT / "raw"
    raw.mkdir(exist_ok=True)
    if args.import_from:
        import_archives(args.import_from, raw)
    if args.download:
        download_archives(raw)
    if not args.import_only:
        collate(raw, ROOT / "citibike_trips_2025.csv", ROOT / "archive_manifest.csv")


if __name__ == "__main__":
    main()
