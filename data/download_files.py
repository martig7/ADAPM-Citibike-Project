"""Download large project inputs without exposing partial files to R."""

from concurrent.futures import ThreadPoolExecutor
from http.client import HTTPException
import shutil
import time
from urllib.request import urlopen


def fetch_files(raw, urls, validate):
    raw.mkdir(parents=True, exist_ok=True)

    def download(url):
        name = url.rsplit("/", 1)[-1]
        destination = raw / name
        if validate(destination):
            print(f"Verified {name}", flush=True)
            return
        partial = raw / (name + ".part")
        for attempt in range(4):
            try:
                with urlopen(url, timeout=90) as response, partial.open("wb") as out:
                    shutil.copyfileobj(response, out, length=1024**2)
                if not validate(partial):
                    raise ValueError("File integrity check failed")
                partial.replace(destination)
                print(f"Downloaded {name}", flush=True)
                return
            except (OSError, HTTPException, ValueError) as exc:
                if attempt == 3 or getattr(exc, "code", None) in (403, 404):
                    raise SystemExit(f"Failed to download {url}: {exc}") from exc
                print(f"Retrying {name}: {exc}", flush=True)
                time.sleep(2 ** attempt)
            finally:
                partial.unlink(missing_ok=True)

    with ThreadPoolExecutor(max_workers=4) as pool:
        list(pool.map(download, urls))
