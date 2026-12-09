# Meson build (experimental)

CMake is the supported build system. This Meson build is an
alternative; it may break.

Run from the repository root:

```sh
# System LLVM
meson setup build scripts/meson --buildtype=release
meson compile -C build

# Fetched LLVM
meson setup build scripts/meson --buildtype=release -Dfetch_llvm=true
meson compile -C build

# Fetched LLVM, specific release (tags: https://github.com/c3lang/llvm-for-c3/releases)
meson setup build scripts/meson --buildtype=release -Dfetch_llvm=true -Dllvm_tag=llvm_23.1.6
```

Fetched LLVM is cached in `$XDG_CACHE_HOME/c3c/llvm` (default
`~/.cache/c3c/llvm`, `%LOCALAPPDATA%\c3c\llvm` on Windows), one
folder per release. `latest` is checked on each configure; when
offline, the last one found is used. Delete old folders to free space.

`meson configure build` lists all options.
