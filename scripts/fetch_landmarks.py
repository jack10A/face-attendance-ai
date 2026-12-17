"""Download the dlib 68-point face landmark model that engine.py needs.

engine.py exits immediately if shape_predictor_68_face_landmarks.dat is not in
the project folder. The file is about 100 MB, so it is not committed.

    python scripts/fetch_landmarks.py

It downloads the official dlib archive (about 64 MB), unpacks it into the
project root, and prints the result. Re-running it does nothing if the model is
already there.
"""

import bz2
import shutil
import sys
import urllib.request
from pathlib import Path

URL = "https://dlib.net/files/shape_predictor_68_face_landmarks.dat.bz2"
ROOT = Path(__file__).resolve().parent.parent
TARGET = ROOT / "shape_predictor_68_face_landmarks.dat"
ARCHIVE = ROOT / "shape_predictor_68_face_landmarks.dat.bz2"


def main() -> int:
    if TARGET.exists():
        print(f"Already here: {TARGET} ({TARGET.stat().st_size / 1e6:.0f} MB)")
        return 0

    print(f"Downloading {URL}")
    try:
        with urllib.request.urlopen(URL, timeout=120) as response, open(ARCHIVE, "wb") as out:
            shutil.copyfileobj(response, out)
    except Exception as exc:
        print(f"Download failed: {exc}")
        print("Download it by hand from http://dlib.net/files/ and unpack it into the project folder.")
        return 1

    print(f"Unpacking into {TARGET}")
    with bz2.open(ARCHIVE, "rb") as src, open(TARGET, "wb") as dst:
        shutil.copyfileobj(src, dst)
    ARCHIVE.unlink()

    print(f"Done: {TARGET} ({TARGET.stat().st_size / 1e6:.0f} MB)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
