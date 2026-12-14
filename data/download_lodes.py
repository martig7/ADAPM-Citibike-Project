"""Download 2024 NY and NJ LODES jobs and block geography for the R loader."""

import gzip
from pathlib import Path
from zlib import error as ZlibError

from download_files import fetch_files

BASE = "https://lehd.ces.census.gov/data/lodes/LODES8/"
RAW = Path(__file__).resolve().parent / "lodes_2024" / "raw"


def valid_gzip(path):
    try:
        with gzip.open(path, "rb") as stream:
            key = b"tabblk2020" if "_xwalk" in path.name else (
                b"w_geocode" if "_wac_" in path.name else b"h_geocode"
            )
            if key not in stream.readline().split(b",") or not stream.readline():
                return False
            # Read to EOF to check the gzip checksum.
            while stream.read(1024**2):
                pass
        return True
    except (OSError, EOFError, ZlibError):
        return False


def main():
    urls = []
    for state in ("ny", "nj"):
        urls.append(f"{BASE}{state}/{state}_xwalk.csv.gz")
        for kind in ("rac", "wac"):
            urls.append(f"{BASE}{state}/{kind}/{state}_{kind}_S000_JT00_2024.csv.gz")
    fetch_files(RAW, urls, valid_gzip)
    print("LODES files ready. Run Rscript data/load_citibike_covariates.R --build next.")


if __name__ == "__main__":
    main()
