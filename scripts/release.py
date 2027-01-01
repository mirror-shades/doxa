"""Package the install trees supplied by `zig build compress`."""

import hashlib
from pathlib import Path
import sys
import tarfile
import zipfile


def files(directory):
    # iterdir propagates read errors. Skipping an unreadable subtree would
    # silently ship a partial Zig toolchain.
    for path in sorted(directory.iterdir()):
        if path.is_dir():
            yield from files(path)
        elif path.name != ".doxa-zig-extracted":
            yield path


def package(root, dest):
    windows = root.name.endswith("-windows-x64")
    suffix = ".exe" if windows else ""
    executables = (root / "bin" / f"doxa{suffix}", root / "lib/zig" / f"zig{suffix}")
    for path in (
        *executables,
        root / "LICENSE",
        root / "lib/std/std.doxa",
        root / "lib/docs/index.md",
        root / "lib/runtime/doxa_rt.zig",
        root / "lib/zig/LICENSE",
        root / "lib/zig/lib/std/std.zig",
    ):
        if not path.is_file() or not path.stat().st_size:
            raise SystemExit(f"Missing or empty release file: {path}")

    archive = dest / (root.name + (".zip" if windows else ".tar.gz"))
    print(f"Packaging {archive.name}", flush=True)
    if windows:
        with zipfile.ZipFile(archive, "w", zipfile.ZIP_DEFLATED) as out:
            for path in files(root):
                out.write(path, path.relative_to(root.parent).as_posix())
    else:
        with tarfile.open(archive, "w:gz", compresslevel=6) as out:
            for path in files(root):
                info = out.gettarinfo(path, path.relative_to(root.parent).as_posix())
                # A Windows build host loses the Unix executables' mode bits.
                info.mode = 0o755 if path in executables else 0o644
                info.uid = info.gid = 0
                info.uname = info.gname = ""
                with path.open("rb") as source:
                    out.addfile(info, source)

    with archive.open("rb") as source:
        digest = hashlib.file_digest(source, "sha256").hexdigest()
    return f"{digest}  {archive.name}\n"


def main():
    if len(sys.argv) < 3:
        raise SystemExit("Run zig build compress to build and package Doxa.")
    prefix = Path(sys.argv[1])
    dest = prefix / "dist"
    dest.mkdir(exist_ok=True)
    checksums = [package(prefix / name, dest) for name in sorted(sys.argv[2:])]
    (dest / "SHA256SUMS").write_text("".join(checksums), encoding="ascii", newline="\n")


if __name__ == "__main__":
    main()
