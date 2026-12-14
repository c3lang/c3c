#!/usr/bin/env bash
# Usage: ./ci_tests.sh <path_to_c3c_binary> [optional_os_mode_override]

# Toggle to show output of successful parallel tasks (true: show, false: hide)
SHOW_SUCCESS_LOGS="${SHOW_SUCCESS_LOGS:-true}"

if [ $# -lt 1 ]; then
    echo "Usage: ./ci_tests.sh <path_to_c3c_binary> [os_mode]"
    exit 1
fi

set -e

# --- Setup Paths & Environment ---

# Resolve Script and Real Root Directory
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
REAL_ROOT_DIR="$(dirname "$(dirname "$SCRIPT_DIR")")"

if [[ "$OSTYPE" == "msys" || "$OSTYPE" == "cygwin" ]]; then
    C3C_BIN="$(cygpath -m "$(realpath "$1")")"
else
    C3C_BIN="$(realpath "$1")"
fi

# Detect OS
SYSTEM_NAME="$(uname -s)"
if [ -n "$2" ]; then
    OS_MODE="$2"
else
    case "$SYSTEM_NAME" in
        CYGWIN*|MINGW*|MSYS*) OS_MODE="windows" ;;
        Darwin*)              OS_MODE="mac" ;;
        Linux*)               OS_MODE="linux" ;;
        *BSD)                 OS_MODE="bsd" ;;
        *)                    OS_MODE="linux" ;;
    esac
fi

echo ">>> Running CI Tests using C3C at: $C3C_BIN"
echo ">>> OS Mode: $OS_MODE (Detected System: $SYSTEM_NAME)"

C3_BACKEND="${C3_BACKEND:-llvm}"
if [[ "$C3_BACKEND" == "c" ]]; then
    # c3c reads the C compiler from C3C_CC. Cross targets (wasm, bsd) need clang.
    export C3C_CC="${C3C_CC:-clang}"
fi

# --- Create Disposable Workspace ---

# Create temp directory
WORK_DIR=$(mktemp -d 2>/dev/null || mktemp -d -t 'c3_ci_tests')
echo ">>> Setting up workspace in: $WORK_DIR"

cleanup() {
    echo ">>> Cleaning up..."
    cd "$REAL_ROOT_DIR" || cd ..
    rm -rf "$WORK_DIR"
}
trap cleanup EXIT

# ROOT_DIR points to the actual source repository
ROOT_DIR="$REAL_ROOT_DIR"

# --- Tests ---

# Helper to run c3c with the correct workspace isolation
run_c3c() {
    TARGET_ARGS=""
    if [[ "$OS_MODE" == "ios" ]]; then TARGET_ARGS="--target ios-aarch64-sim"; fi
    BACKEND_ARGS=""
    if [[ -n "$C3_BACKEND" && "$C3_BACKEND" != "llvm" ]]; then
        BACKEND_ARGS="--backend=$C3_BACKEND"
    fi
    "$C3C_BIN" $TARGET_ARGS $BACKEND_ARGS --output-dir "$MY_WORK_DIR" --build-dir "$MY_WORK_DIR" --obj-out "$MY_WORK_DIR" "$@"
}

# Helper for ios to simulate compile-run
sim_run() {
    local source_file="$1"
    shift
    local source_name=$(basename "$source_file")
    local target_name="${source_name%.*}"
    local compile_args=()

    while [[ $# -gt 0 ]]; do
        if [[ "$1" == "--" ]]; then
            shift
            break
        fi
        compile_args+=("$1")
        shift
    done

    run_c3c compile "$source_file" "${compile_args[@]}" -o "$target_name"
    xcrun simctl spawn booted "$MY_WORK_DIR/$target_name" "$@" 2>/dev/null || true
}

run_examples() {
    local MY_WORK_DIR="$WORK_DIR/examples"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Standard Examples ---"
    cd "$ROOT_DIR/resources"

    run_c3c compile examples/base64.c3
    run_c3c compile examples/binarydigits.c3
    run_c3c compile examples/brainfk.c3
    run_c3c compile examples/factorial_macro.c3
    run_c3c compile examples/fasta.c3
    run_c3c compile examples/gameoflife.c3
    run_c3c compile examples/hash.c3
    run_c3c compile examples/http_server.c3
    run_c3c compile-only examples/levenshtein.c3
    run_c3c compile-only --single-module=yes examples/levenshtein.c3 # --single-module test
    run_c3c compile examples/load_world.c3
    run_c3c compile-only examples/map.c3
    run_c3c compile examples/mandelbrot.c3
    run_c3c compile examples/plus_minus.c3
    run_c3c compile examples/nbodies.c3
    run_c3c compile examples/spectralnorm.c3
    run_c3c compile examples/swap.c3
    run_c3c compile examples/contextfree/boolerr.c3
    run_c3c compile examples/contextfree/dynscope.c3
    run_c3c compile examples/contextfree/guess_number.c3
    run_c3c compile examples/contextfree/multi.c3
    run_c3c compile examples/contextfree/cleanup.c3

    if [[ "$OS_MODE" == "ios" ]]; then 
        sim_run examples/hello_world_many.c3
        sim_run examples/time.c3
        sim_run examples/fannkuch-redux.c3
        sim_run examples/contextfree/boolerr.c3
        sim_run examples/ls.c3
        sim_run examples/args.c3 -- foo -bar "baz baz"
    else 
        run_c3c compile-run examples/hello_world_many.c3
        run_c3c compile-run examples/time.c3
        run_c3c compile-run examples/fannkuch-redux.c3
        run_c3c compile-run examples/contextfree/boolerr.c3
        run_c3c compile-run examples/load_world.c3
        run_c3c compile-run examples/process.c3
        run_c3c compile-run examples/ls.c3
        run_c3c compile-run examples/args.c3 -- foo -bar "baz baz"
    fi

    if [[ "$OS_MODE" == "linux" ]]; then
        run_c3c compile-run --linker=builtin linux_stack.c3 || echo "Warning: linux_stack builtin linker skipped"
        run_c3c compile-run linux_stack.c3
    fi

    run_c3c compile --no-entry --test -g --threads 1 --target macos-x64 examples/constants.c3
}

run_cli_tests() {
    local MY_WORK_DIR="$WORK_DIR/cli"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running CLI Tests (init/vendor) ---"

    # Test init
    (
        cd "$MY_WORK_DIR"
        "$C3C_BIN" init-lib mylib
        "$C3C_BIN" init myproject
        (cd myproject && "$C3C_BIN" benchmark myproject --suppress-run)
        rm -rf mylib.c3l myproject
    )

    # Test vendor-fetch
    if [ -n "$SKIP_NETWORK_TESTS" ]; then
        echo "Skipping vendor-fetch (network tests disabled)"
    else
        echo "Testing vendor-fetch..."
        cd "$MY_WORK_DIR"
        mkdir -p lib
        if ! "$C3C_BIN" --stdlib "$ROOT_DIR/lib" vendor-fetch raylib6; then
            echo "::warning::vendor-fetch failed. Skipping dependent tests."
            return
        fi

        if [ -f "/etc/alpine-release" ] || [[ "$SYSTEM_NAME" == *"BSD" ]] || [[ "$OS_MODE" == "ios" ]] || [[ "$OS_MODE" == "android" ]]; then
            echo "::warning::Skipping raylib_arkanoid (vendor raylib doesn't support this platform)"
            return
        fi
        run_c3c compile --stdlib "$ROOT_DIR/lib" --libdir "$MY_WORK_DIR" --lib raylib6 --print-linking "$ROOT_DIR/resources/examples/raylib/raylib_arkanoid.c3"
    fi
}

run_dynlib_tests() {
    local MY_WORK_DIR="$WORK_DIR/dynlib"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Dynamic Lib Tests ---"
    # Skip openbsd and android
    if [[ "$SYSTEM_NAME" == *"OpenBSD"* ]] || [[ "$OS_MODE" == "android" ]]; then return; fi

    cd "$MY_WORK_DIR"
    run_c3c -vv dynamic-lib "$ROOT_DIR/resources/examples/dynlib-test/add.c3" -o add

    # Regression: two independently built C3 dynamic libraries loaded into one
    # (non-C3) host via dlopen. Each carries its own runtime, so the second's
    # startup must initialise only its own image -- this used to crash on macOS.
    if [[ "$OS_MODE" == "mac" || "$OS_MODE" == "linux" ]]; then
        run_c3c -vv dynamic-lib "$ROOT_DIR/resources/examples/dynlib-test/add2.c3" -o add2
        if [[ "$OS_MODE" == "mac" ]]; then
            cc "$ROOT_DIR/resources/examples/dynlib-test/test_multi.c" -o multi
        else
            cc "$ROOT_DIR/resources/examples/dynlib-test/test_multi.c" -ldl -o multi
        fi
        ./multi
    fi

    if [[ "$OS_MODE" == "mac" ]]; then
        local DL_DIR="$ROOT_DIR/resources/examples/dynlib-test"
        run_c3c -vv dynamic-lib "$DL_DIR/linked_a.c3" "$DL_DIR/linked_foo.c3" -o linked_a
        run_c3c -vv dynamic-lib "$DL_DIR/linked_b.c3" "$DL_DIR/linked_foo.c3" -o linked_b
        run_c3c -vv compile-run "$DL_DIR/linked_main.c3" "$DL_DIR/linked_foo.c3" -l linked_a.dylib -l linked_b.dylib
    fi

    if [[ "$OS_MODE" == "windows" ]]; then
        run_c3c -vv compile-run "$ROOT_DIR/resources/examples/dynlib-test/test.c3" -l "add.lib"
    elif [[ "$OS_MODE" == "mac" ]]; then
        run_c3c -vv compile-run "$ROOT_DIR/resources/examples/dynlib-test/test.c3" -l "add.dylib"
    elif [[ "$OS_MODE" == "ios" ]]; then
        sim_run "$ROOT_DIR/resources/examples/dynlib-test/test.c3" -vv -l "add.dylib"
    else
        if [ -f "add.so" ]; then mv "add.so" "libadd.so"; fi
        cc "$ROOT_DIR/resources/examples/dynlib-test/test.c" -L. -ladd -Wl,-rpath=. -o a.out
        ./a.out
        run_c3c compile-run "$ROOT_DIR/resources/examples/dynlib-test/test.c3" -L . -l add -z -Wl,-rpath=.
    fi
}

run_staticlib_tests() {
    local MY_WORK_DIR="$WORK_DIR/staticlib"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Static Lib Tests ---"
    cd "$MY_WORK_DIR"

    if [[ "$OS_MODE" == "windows" ]]; then
        run_c3c -vv static-lib "$ROOT_DIR/resources/examples/staticlib-test/add.c3" -o add
        run_c3c -vv compile-run "$ROOT_DIR/resources/examples/staticlib-test/test.c3" -l "add.lib"
    else
        run_c3c -vv static-lib "$ROOT_DIR/resources/examples/staticlib-test/add.c3" -o libadd
        if [[ "$SYSTEM_NAME" == *"NetBSD"* ]]; then ranlib libadd.a; fi

        if [[ "$SYSTEM_NAME" == *"OpenBSD"* ]]; then
             cc "$ROOT_DIR/resources/examples/staticlib-test/test.c" -L. -ladd -lexecinfo -lm -lpthread -o a.out
        elif [[ "$SYSTEM_NAME" == "Linux" ]]; then
             cc "$ROOT_DIR/resources/examples/staticlib-test/test.c" -L. -ladd -ldl -lm -lpthread -o a.out
        elif [[ "$OS_MODE" == "ios" ]]; then
            xcrun -sdk iphonesimulator clang "$ROOT_DIR/resources/examples/staticlib-test/test.c" -L. -ladd -o a.out
        else
             # Mac / NetBSD
             cc "$ROOT_DIR/resources/examples/staticlib-test/test.c" -L. -ladd -o a.out
        fi
        if [[ "$OS_MODE" == "ios" ]]; then
            xcrun simctl spawn booted ./a.out
            sim_run "$ROOT_DIR/resources/examples/staticlib-test/test.c3" -L . -l add
        else 
            ./a.out
            run_c3c compile-run "$ROOT_DIR/resources/examples/staticlib-test/test.c3" -L . -l add
        fi
    fi
}

run_sourcelib_tests() {
    local MY_WORK_DIR="$WORK_DIR/sourcelib"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Source Lib Tests ---"
    cd "$ROOT_DIR/resources/examples/sourcelib-test"

    # Build the library from a project target, first compressed, then as a directory replacing the file.
    for flags in "" "--no-compress"; do
        run_c3c build sourcelib $flags
        if [[ "$OS_MODE" == "ios" ]]; then
            sim_run "$ROOT_DIR/resources/examples/sourcelib-test/test.c3" --libdir "$MY_WORK_DIR" --lib sourcelib
        else
            run_c3c compile-run "$ROOT_DIR/resources/examples/sourcelib-test/test.c3" --libdir "$MY_WORK_DIR" --lib sourcelib
        fi
    done

    # Build the library without a project.
    run_c3c source-lib src/sourcelib.c3 src/extra/double.c3 -o standalone
}

run_testproject() {
    local MY_WORK_DIR="$WORK_DIR/testproject"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Test Project ---"
    cd "$ROOT_DIR/resources/testproject"

    ARGS="--trust=full"

    if [[ "$OS_MODE" == "linux" || "$OS_MODE" == "mac" || "$OS_MODE" == "ios" ]]; then
        ARGS="$ARGS --linker=builtin"

        if [ -f "/etc/alpine-release" ]; then
            ARGS="$ARGS --linux-libc=musl"
        fi
    fi

    if [[ "$OS_MODE" == "ios" ]]; then
        run_c3c build -vv $ARGS
        xcrun simctl spawn booted "$MY_WORK_DIR/hello_world" 2>/dev/null || true
    else
        run_c3c run -vv $ARGS
    fi
    run_c3c clean

    if [[ "$OS_MODE" == "windows" ]]; then
        echo "Running Test Project (hello_world_win32)..."
        run_c3c -vv --emit-llvm run hello_world_win32 $ARGS
        run_c3c clean
        run_c3c -vv build hello_world_win32_lib $ARGS
    fi
}

run_wasm_compile() {
    local MY_WORK_DIR="$WORK_DIR/wasm"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running WASM Compile Check ---"
    cd "$ROOT_DIR/resources/testfragments"
    run_c3c compile --target wasm32 -g0 --no-entry -Os wasm4.c3
}

run_bsd_cross_compile() {
    # Skip if running in a container, Nix, or non-standard targets (android, native bsd) to avoid redundant uncached downloads
    if [ -f /etc/alpine-release ] || [ -f /.dockerenv ] || [ -n "$NIX_BUILD_TOP" ]; then
        echo "Skipping BSD cross-compilation test in container/Nix environment."
        return
    fi
    if [[ "$OS_MODE" != "linux" && "$OS_MODE" != "mac" && "$OS_MODE" != "windows" ]]; then
        echo "Skipping BSD cross-compilation test on target $OS_MODE."
        return
    fi

    local MY_WORK_DIR="$WORK_DIR/bsd_cross"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running BSD Cross-Compile Check ---"

    local SYSROOT_DIR="$REAL_ROOT_DIR/.cache/freebsd-sysroot"
    local CACHE_TXZ="$REAL_ROOT_DIR/.cache/base.txz"
    if [ ! -d "$SYSROOT_DIR" ]; then
        echo "Preparing FreeBSD sysroot..."
        mkdir -p "$REAL_ROOT_DIR/.cache"
        if [ ! -f "$CACHE_TXZ" ]; then
            echo "Downloading FreeBSD base.txz..."
            if command -v wget &> /dev/null; then
                wget -q -O "$CACHE_TXZ" https://download.freebsd.org/releases/amd64/15.0-RELEASE/base.txz
            else
                curl -sSL -o "$CACHE_TXZ" https://download.freebsd.org/releases/amd64/15.0-RELEASE/base.txz
            fi
        fi
        echo "Extracting sysroot files to .cache/freebsd-sysroot..."
        mkdir -p "$SYSROOT_DIR"
        if [[ "$OS_MODE" == "windows" ]]; then
            # Windows tar cannot create POSIX symlinks and exits with code 2 for those failures.
            # We tolerate this: the actual .a/.o files we need are still extracted correctly.
            # We redirect stderr to /dev/null to avoid polluting the GitHub Actions log with symlink warnings.
            tar -xf "$CACHE_TXZ" -C "$SYSROOT_DIR" ./usr/lib ./lib ./libexec/ld-elf.so.1 2> /dev/null || true
        else
            tar -xf "$CACHE_TXZ" -C "$SYSROOT_DIR" ./usr/lib ./lib ./libexec/ld-elf.so.1
        fi
        # Verify the critical linker inputs were actually extracted regardless of symlink failures.
        if [ ! -f "$SYSROOT_DIR/usr/lib/libc.a" ] || [ ! -f "$SYSROOT_DIR/usr/lib/crt1.o" ]; then
            echo "ERROR: FreeBSD sysroot extraction failed - libc.a or crt1.o missing from $SYSROOT_DIR"
            exit 1
        fi
    fi

    cd "$MY_WORK_DIR"
    echo 'import std; fn void main() { io::printn("Hello BSD"); }' > main.c3

    run_c3c compile --target freebsd-x64 --bsd-sysroot "$SYSROOT_DIR" main.c3
    echo "BSD cross-compilation successfully linked executable."
}

run_http_server_tests() {
    local MY_WORK_DIR="$WORK_DIR/http"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running HTTP Server Integration Tests ---"

    if [ -n "$SKIP_NETWORK_TESTS" ]; then
        echo "Skipping HTTP server request tests (network tests disabled)"
        return
    fi

    if ! command -v curl &> /dev/null; then
        echo "::warning::curl not found, skipping HTTP server integration tests"
        return
    fi

    cd "$ROOT_DIR/resources/examples"
    run_c3c compile -O1 http_server.c3

    OUTPUT_BIN="$MY_WORK_DIR/http_server"
    if [[ "$OS_MODE" == "windows" ]]; then
        OUTPUT_BIN="$MY_WORK_DIR/http_server.exe"
    fi

    PORT=$(( 8085 + $RANDOM % 10000 ))
    echo "Starting server on port $PORT..."

    kill_server() {
        if [ -n "$SERVER_PID" ]; then
            kill $SERVER_PID 2>/dev/null || true
        fi
        if [[ "$OS_MODE" == "ios" ]]; then
            xcrun simctl spawn booted pkill -f "$OUTPUT_BIN" 2>/dev/null || true
        fi
    }

    if [[ "$OS_MODE" == "ios" ]]; then
        tail -f /dev/null | xcrun simctl spawn booted "$OUTPUT_BIN" -p $PORT -r "$ROOT_DIR/resources/examples" > "$MY_WORK_DIR/server.log" 2>&1 &
        SERVER_PID=$!
    else
        "$OUTPUT_BIN" -p $PORT -r "$ROOT_DIR/resources/examples" > "$MY_WORK_DIR/server.log" 2>&1 &
        SERVER_PID=$!
    fi

    # Poll until server is responding.
    # iOS simulator startup is slow (xcrun simctl attach + binary load can take 10-20s).
    POLL_ITERS=$([[ "$OS_MODE" == "ios" ]] && echo 150 || echo 30)  # 30s / 6s
    SERVER_READY=false
    for ((i = 1; i <= POLL_ITERS; i++)); do
        kill -0 "$SERVER_PID" 2>/dev/null || { echo "::error::HTTP server process exited unexpectedly."; break; }
        if curl -s -o /dev/null "http://127.0.0.1:$PORT/"; then
            SERVER_READY=true
            break
        fi
        sleep 0.2
    done

    if [ "$SERVER_READY" != "true" ]; then
        echo "::error::HTTP server failed to start or respond on port $PORT within timeout."
        echo "--- Server Log Output ---"
        cat "$MY_WORK_DIR/server.log" 2>/dev/null || true
        kill_server
        exit 1
    fi

    # Test root path (directory listing)
    echo "Testing GET /"
    HTTP_STATUS=$(curl -s -o /dev/null -w "%{http_code}" "http://127.0.0.1:$PORT/" || echo "000")
    if [ "$HTTP_STATUS" != "200" ]; then
        echo "::error::HTTP GET / failed with status $HTTP_STATUS."
        echo "--- Server Log Output ---"
        cat "$MY_WORK_DIR/server.log" 2>/dev/null || true
        kill_server
        exit 1
    fi

    # Test served file
    echo "Testing GET /http_server.c3"
    HTTP_STATUS=$(curl -s -o /dev/null -w "%{http_code}" "http://127.0.0.1:$PORT/http_server.c3" || echo "000")
    if [ "$HTTP_STATUS" != "200" ]; then
        echo "::error::HTTP GET /http_server.c3 failed with status $HTTP_STATUS."
        echo "--- Server Log Output ---"
        cat "$MY_WORK_DIR/server.log" 2>/dev/null || true
        kill_server
        exit 1
    fi

    # Test missing file (404 expected)
    echo "Testing 404 for invalid path"
    HTTP_STATUS=$(curl -s -o /dev/null -w "%{http_code}" "http://127.0.0.1:$PORT/does_not_exist_404_test" || echo "000")
    if [ "$HTTP_STATUS" != "404" ]; then
        echo "::error::HTTP GET /does_not_exist_404_test expected 404, but got $HTTP_STATUS."
        echo "--- Server Log Output ---"
        cat "$MY_WORK_DIR/server.log" 2>/dev/null || true
        kill_server
        exit 1
    fi

    echo "HTTP Server Integration Tests passed."
    kill_server
}

run_watch_tests() {
    "$C3C_BIN" utest
    mkdir -p "$MY_WORK_DIR"
    cd "$MY_WORK_DIR"
    local WATCH_PID="" WATCH_NOISE_PID="" WATCH_RUNS=0 WATCH_LOG="$MY_WORK_DIR/watch.log"
    local WATCH_BACKEND=()
    if [[ "$C3_BACKEND" != "llvm" ]]; then WATCH_BACKEND=("--backend=$C3_BACKEND"); fi

    watch_cleanup() {
        local i
        if [ -n "$WATCH_NOISE_PID" ]; then
            kill "$WATCH_NOISE_PID" 2>/dev/null || true
            wait "$WATCH_NOISE_PID" 2>/dev/null || true
            WATCH_NOISE_PID=""
        fi
        if [ -n "$WATCH_PID" ]; then
            kill "$WATCH_PID" 2>/dev/null || true
            for ((i = 0; i < 50; i++)); do
                kill -0 "$WATCH_PID" 2>/dev/null || break
                sleep 0.1
            done
            kill -KILL "$WATCH_PID" 2>/dev/null || true
            wait "$WATCH_PID" 2>/dev/null || true
            WATCH_PID=""
        fi
    }
    trap watch_cleanup EXIT

    watch_start() {
        WATCH_RUNS=0
        "$C3C_BIN" "${WATCH_BACKEND[@]}" -v "$@" --watch > "$WATCH_LOG" 2>&1 &
        WATCH_PID=$!
    }

    watch_finished() {
        local expected=$1 count i
        for ((i = 0; i < 1800; i++)); do
            count=$(grep -c '^Watching for changes\.$' "$WATCH_LOG" || true)
            if [ "$count" -gt "$WATCH_RUNS" ]; then
                WATCH_RUNS=$((WATCH_RUNS + 1))
                if [ "$(grep '^Watch: build finished (' "$WATCH_LOG" | sed -n "${WATCH_RUNS}p")" = "Watch: build finished ($expected)." ]; then
                    return
                fi
                break
            fi
            kill -0 "$WATCH_PID" 2>/dev/null || break
            sleep 0.1
        done
        cat "$WATCH_LOG"
        echo "::error::Watch build $((WATCH_RUNS + 1)) did not finish with status $expected."
        return 1
    }

    watch_quiet() {
        sleep 0.7
        local count
        count=$(grep -c '^Watching for changes\.$' "$WATCH_LOG" || true)
        if [ "$count" -ne "$WATCH_RUNS" ] || ! kill -0 "$WATCH_PID" 2>/dev/null; then
            cat "$WATCH_LOG"
            echo "::error::Unexpected watch rebuild or exit."
            return 1
        fi
    }

    watch_output() {
        local text=$1 i
        for ((i = 0; i < 1800; i++)); do
            if grep -q "^${text}$" "$WATCH_LOG"; then return; fi
            if grep -q '^Watch: build finished ([^0]' "$WATCH_LOG"; then break; fi
            kill -0 "$WATCH_PID" 2>/dev/null || break
            sleep 0.1
        done
        cat "$WATCH_LOG"
        echo "::error::Watcher did not produce '$text'."
        return 1
    }

    watch_process_status() {
        local pid
        for pid in "$@"; do
            if [ -r "/proc/$pid/status" ]; then
                grep -E '^(Name|State|Pid|PPid|NSpgid):' "/proc/$pid/status" || true
            else
                ps -p "$pid" -o pid,ppid,pgid,stat,comm || true
            fi
        done
    }

    watch_process_running() {
        kill -0 "$1" 2>/dev/null || return 1
        # A container's PID 1 may leave terminated grandchildren unreaped.
        if [ -r "/proc/$1/status" ] && grep -q '^State:[[:space:]]*Z' "/proc/$1/status"; then return 1; fi
        return 0
    }

    local command source
    printf 'module watch_main;\nfn int main() { return 0; }\n' > main.c3
    printf 'module watch_tests;\nfn void example() @test { assert(true); }\n' > test.c3
    for command in compile compile-only compile-run compile-test compile-benchmark; do
        source=main.c3
        if [[ "$command" == "compile-test" || "$command" == "compile-benchmark" ]]; then source=test.c3; fi
        watch_start "$command" "$source" --suppress-run
        watch_finished 0
        printf '\n' >> "$source"
        watch_finished 0
        watch_quiet
        watch_cleanup
    done

    watch_start compile-only main.c3
    watch_finished 0
    (
        trap - EXIT
        for ((j = 0; j < 2000; j++)); do
            touch noise.tmp
            rm noise.tmp
            sleep 0.01
        done
    ) &
    WATCH_NOISE_PID=$!
    printf '\n' >> main.c3
    watch_finished 0
    if ! kill -0 "$WATCH_NOISE_PID" 2>/dev/null; then
        echo "::error::Unrelated events prevented the watcher from rebuilding."
        return 1
    fi
    watch_cleanup

    mkdir -p 'src with spaces'
    cp main.c3 'src with spaces/main.c3'
    watch_start compile-only 'src with spaces' --build-dir 'src with spaces/build'
    watch_finished 0
    printf 'invalid source\n' > replacement.tmp
    mv replacement.tmp 'src with spaces/main.c3'
    watch_finished 1
    cp main.c3 replacement.tmp
    mv replacement.tmp 'src with spaces/main.c3'
    watch_finished 0
    watch_quiet
    cp main.c3 replacement.tmp
    mv replacement.tmp 'src with spaces/main.c3'
    watch_quiet
    mkdir -p 'src with spaces/new/nested'
    printf 'module extra;\n' > replacement.tmp
    mv replacement.tmp 'src with spaces/new/nested/extra.c3'
    watch_finished 0
    mv 'src with spaces/new/nested/extra.c3' 'src with spaces/new/nested/renamed.c3'
    watch_finished 0
    rm 'src with spaces/new/nested/renamed.c3'
    watch_finished 0
    mkdir -p 'src with spaces/build'
    printf 'module generated;\n' > 'src with spaces/build/generated.c3'
    watch_quiet
    {
        printf 'module watch_main;\n'
        sleep 0.01
        printf 'fn int main() { return 0; }\n\n'
    } > 'src with spaces/main.c3'
    watch_finished 0
    watch_quiet
    watch_cleanup

    watch_start compile-only missing.c3
    watch_finished 1
    cp main.c3 replacement.tmp
    mv replacement.tmp missing.c3
    watch_finished 0
    rm missing.c3
    watch_finished 1
    watch_cleanup

    if [[ "$OS_MODE" != "windows" ]]; then
        mkdir -p links targets
        cp main.c3 targets/first.c3
        cp main.c3 targets/second.c3
        ln -s ../targets/first.c3 links/main.c3
        watch_start compile-only links/main.c3
        watch_finished 0
        printf '\n' >> targets/first.c3
        watch_finished 0
        printf '\n\n' >> targets/second.c3
        ln -s ../targets/second.c3 links/replacement
        mv -f links/replacement links/main.c3
        watch_finished 0
        printf '\n' >> targets/second.c3
        watch_finished 0
        watch_quiet
        watch_cleanup
    fi

    mkdir -p project/src project/extra external
    cp main.c3 project/src/main.c3
    printf 'module external;\n' > external/extra.c3
    printf 'module extra;\n' > project/extra/extra.c3
    printf '{"sources":["src/**","extra/**","../external/**"],"targets":{"app":{"type":"executable"}}}\n' > project/project.json
    watch_start build --path project/src
    watch_finished 0
    printf '\n' >> external/extra.c3
    watch_quiet
    printf '\n' >> project/extra/extra.c3
    watch_finished 0
    cp project/project.json config.tmp
    printf '{' > replacement.tmp
    mv replacement.tmp project/project.json
    watch_finished 1
    mv config.tmp project/project.json
    watch_finished 0
    watch_quiet
    watch_cleanup

    cat > running.c3 <<'EOF'
module watch_running;
import std::io;
import std::io::file;
import std::thread;
fn int main()
{
    io::printn("WATCH_FIRST");
    io::stdout().flush()!!;
    while (!file::exists("release")) thread::sleep_ms(10)!!;
    return 0;
}
EOF
    watch_start compile-run running.c3
    watch_output WATCH_FIRST
    sed 's/WATCH_FIRST/WATCH_SECOND/' running.c3 > replacement.tmp
    mv replacement.tmp running.c3
    touch release
    watch_finished 0
    watch_output WATCH_SECOND
    watch_finished 0
    watch_quiet
    watch_cleanup
    if [[ "$OS_MODE" != "windows" ]]; then
        rm release
        sed 's/import std::io;/import std::io; import std::os::posix;/' running.c3 |
            sed 's/io::printn("WATCH_SECOND");/io::printfn("WATCH_PID:%d", posix::getpid());/' > replacement.tmp
        mv replacement.tmp running.c3
        watch_start compile-run running.c3
        watch_output 'WATCH_PID:[0-9][0-9]*'
        local child_pid status=0
        child_pid=$(sed -n 's/^WATCH_PID://p' "$WATCH_LOG" | head -n 1)
        echo "Watch shutdown: watcher=$WATCH_PID program=$child_pid"
        watch_process_status "$WATCH_PID" "$child_pid"
        if ! watch_process_running "$child_pid"; then
            echo "::error::Shutdown test program exited before interruption."
            return 1
        fi
        kill -TERM "$WATCH_PID"
        for ((i = 0; i < 100; i++)); do
            kill -0 "$WATCH_PID" 2>/dev/null || break
            sleep 0.1
        done
        if kill -0 "$WATCH_PID" 2>/dev/null; then
            watch_process_status "$WATCH_PID" "$child_pid"
            cat "$WATCH_LOG"
            echo "::error::Watcher did not stop after SIGTERM."
            return 1
        fi
        wait "$WATCH_PID" || status=$?
        WATCH_PID=""
        if [ "$status" -ne 143 ]; then
            echo "::error::Unexpected watcher shutdown status: $status."
            return 1
        fi
        for ((i = 0; i < 100; i++)); do
            watch_process_running "$child_pid" || break
            sleep 0.1
        done
        if watch_process_running "$child_pid"; then
            watch_process_status "$child_pid"
            cat "$WATCH_LOG"
            kill -KILL "$child_pid" 2>/dev/null || true
            echo "::error::Watcher left its executed program running."
            return 1
        fi
        if kill -0 "$child_pid" 2>/dev/null; then watch_process_status "$child_pid"; fi
    fi
    trap - EXIT
    echo "Watch integration tests passed."
}

run_unit_tests() {
    local MY_WORK_DIR="$WORK_DIR/unit"
    mkdir -p "$MY_WORK_DIR"

    echo "--- Running Unit Tests ---"
    cd "$ROOT_DIR/test"

    UNIT_TEST_ARGS="-O1"
    if [[ "$OS_MODE" != "bsd" ]]; then
        if [[ "$OS_MODE" == "ios" ]]; then
            UNIT_TEST_ARGS="$UNIT_TEST_ARGS -D SLOW_TESTS --suppress-run"
        else
            UNIT_TEST_ARGS="$UNIT_TEST_ARGS -D SLOW_TESTS -D RUN_PROCESS_TESTS"
        fi
    fi

    run_c3c compile-test unit $UNIT_TEST_ARGS
    if [[ "$OS_MODE" == "ios" ]]; then
        xcrun simctl spawn booted "$MY_WORK_DIR/testrun" 2>/dev/null || true
    fi

    RUNNER_ARGS=("--no-terminal")
    if [[ -n "$C3_BACKEND" && "$C3_BACKEND" != "llvm" ]]; then
        RUNNER_ARGS+=("--backend=$C3_BACKEND")
    fi

    echo "--- Running Test Suite Runner ---"
    (
        cd "$MY_WORK_DIR"
        if [[ "$OS_MODE" == "ios" ]]; then
            sim_run "$ROOT_DIR/test/src/test_suite_runner.c3" -O1 -- "$C3C_BIN" "$ROOT_DIR/test/test_suite/" "${RUNNER_ARGS[@]}"
        else
            run_c3c compile-run -O1 "$ROOT_DIR/test/src/test_suite_runner.c3" -- "$C3C_BIN" "$ROOT_DIR/test/test_suite/" "${RUNNER_ARGS[@]}"
        fi
    )
}

# --- Execution ---

PIDS=()

# Function to run a suite and capture its output in the background
run_parallel() {
    local name=$1
    local func=$2
    local MY_WORK_DIR="$WORK_DIR/$name"
    local log="$WORK_DIR/$name.log"

    (
        set +e
        # Inner subshell handles the actual test execution with 'set -e'
        ( set -e; $func ) > "$log" 2>&1
        local status=$?

        if [ $status -eq 0 ]; then
            echo "SUCCESS: $name"
            if [ "$SHOW_SUCCESS_LOGS" = "true" ]; then
                echo "--------------------------------------------------------------------------------"
                cat "$log"
                echo "--------------------------------------------------------------------------------"
            fi
        else
            echo "FAILED: $name (see log below)"
            echo "--------------------------------------------------------------------------------"
            cat "$log"
            echo "--------------------------------------------------------------------------------"
            echo "Directory listing for $MY_WORK_DIR:"
            ls -R "$MY_WORK_DIR" || true
            echo "--------------------------------------------------------------------------------"
            exit 1
        fi
    ) &
    PIDS+=($!)
}

# Run everything except Unit Tests in parallel
run_parallel examples run_examples
run_parallel cli run_cli_tests
run_parallel dynlib run_dynlib_tests
run_parallel staticlib run_staticlib_tests
run_parallel testproject run_testproject
run_parallel sourcelib run_sourcelib_tests
run_parallel wasm run_wasm_compile
run_parallel bsd_cross run_bsd_cross_compile
run_parallel http run_http_server_tests
run_parallel watch run_watch_tests

# Wait for background tasks
exit_code=0
for p in "${PIDS[@]}"; do
    wait "$p" || exit_code=1
done

if [ $exit_code -ne 0 ]; then
    echo "::error::One or more parallel test suites failed."
    exit 1
fi

# Run unit tests last in the foreground
run_unit_tests

echo ">>> All CI Tests Passed Successfully!"
