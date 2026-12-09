#!/usr/bin/env python3
# copy_stdlib.py <src_lib_dir> <dst_lib_dir>
#   Replace dst with a copy of src (stdlib in the build dir).
# copy_stdlib.py --prune <src_std_dir> <dst_std_dir_relative_to_prefix>
#   Install script: delete installed files no longer in src, like CMake's
#   REMOVE_RECURSE of lib/c3/std. install_subdir() only adds or overwrites.
import os
import shutil
import sys
from pathlib import Path


def prune(src, dst):
    if not dst.is_dir():
        return
    dry_run = os.environ.get("MESON_INSTALL_DRY_RUN") == "1"
    quiet = os.environ.get("MESON_INSTALL_QUIET") == "1"
    # Deepest paths first, so emptied directories can be removed.
    for path in sorted(dst.rglob("*"), key=lambda p: len(p.parts), reverse=True):
        if (src / path.relative_to(dst)).exists():
            continue
        if not quiet:
            print(f"Removing stale {path}")
        if dry_run:
            continue
        if path.is_dir() and not path.is_symlink():
            if not any(path.iterdir()):
                path.rmdir()
        else:
            path.unlink()


args = sys.argv[1:]
if len(args) == 3 and args[0] == "--prune":
    prune(Path(args[1]), Path(os.environ["MESON_INSTALL_DESTDIR_PREFIX"]) / args[2])
elif len(args) == 2:
    src, dst = Path(args[0]), Path(args[1])
    if src.resolve() != dst.resolve():
        if dst.exists():
            shutil.rmtree(dst)
        shutil.copytree(src, dst)
else:
    print(f"Usage: {sys.argv[0]} [--prune] <src> <dst>")
    sys.exit(1)
