"""Packs folders into one archive, the same byte for byte wherever and whenever it is made: pack.py ROOT ARCHIVE FOLDER..."""

import gzip, os, sys, tarfile

root, archive, *folders = sys.argv[1:]
names = sorted(os.path.relpath(os.path.join(place, file), root) for top in folders for place, _, files in os.walk(os.path.join(root, top)) for file in files)
with open(archive, "wb") as raw, gzip.GzipFile("", "wb", 9, raw, 0) as zipped, tarfile.open(fileobj=zipped, mode="w", format=tarfile.USTAR_FORMAT) as tar:
    for name in names:
        path = os.path.join(root, name)
        info = tar.gettarinfo(path, name)
        info.uid = info.gid = info.mtime = 0
        info.uname = info.gname = ""
        info.mode = 0o755 if info.mode & 0o100 else 0o644
        with open(path, "rb") as file:
            tar.addfile(info, file)
