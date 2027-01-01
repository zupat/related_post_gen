#!/usr/bin/env bash

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

# Read the first arg passed to the script
first_arg=$1
outfile=$2

# only truncate file when this is empty, otherwise append
appendToFile=$3

if [ -z "$appendToFile" ]; then
    runs=10
    slow_lang_runs=10
else
    runs=3
    slow_lang_runs=2
fi

# A run that takes longer than this many seconds is not repeated: the slowest
# languages spend minutes on a single 60k run and extra samples of an already
# slow implementation do not change the published averages enough to justify
# the wall-clock time. Override with e.g. LONG_RUN_THRESHOLD_SECONDS=60, or set
# it to 0 to always repeat (the old behaviour).
long_run_threshold_seconds="${LONG_RUN_THRESHOLD_SECONDS:-30}"

if [[ -n $outfile ]]; then

    if [ -f "$outfile" ] && [ -z "$appendToFile" ]; then
        truncate -s 0 "$outfile"
    fi

    # Runners cd into their own directory before writing, and some go two levels
    # deep (eg. fsharp/jit), so a plain "../$outfile" ended up in the wrong
    # place. Resolve it once: every "tee -a $outfile" then hits the same file,
    # wherever the runner cd'd to.
    outfile="$(cd "$(dirname "$outfile")" && pwd)/$(basename "$outfile")"
    outfile_size_before=0
    if [ -f "$outfile" ]; then
        outfile_size_before=$(wc -c < "$outfile")
    fi
fi

time="$(which gtime 2>/dev/null || which time 2>/dev/null)"
if [[ -z "${time}" ]]; then
    echo 'time or gtime must be available in $PATH'
    exit 1
fi

run_command() {
    local title="$1"
    local num_times="$2"
    local cmd="$3"

    if [ -z "$title" ] || [ -z "$cmd" ] || [ -z "$num_times" ]; then
        echo "Error: Invalid input. Usage: run_command <title> <num_of_times> <command> [args...]"
        return 1
    fi

    # remove the first three args
    shift 3

    # Determine which time command to use
    local TIME_CMD="time"
    if [ "$(uname)" = "Darwin" ]; then
        if command -v gtime >/dev/null 2>&1; then
            TIME_CMD="gtime"
        else
            echo "Error: GNU time (gtime) is required on macOS. Please install it using Homebrew:"
            echo "       brew install gnu-time"
            return 1
        fi
    fi

    # Use awk to indent the output so it shows up as a codeblock in markdown
    if [ -z "$outfile" ]; then
        # outfile is empty, so write to stdout
        echo -e "$title:\n"
    else
        # write to a file and stdout
        echo -e "\n$title:\n" | tee -a "$outfile"
    fi

    # Capture each run's output together with GNU time's summary so we can see
    # how long the run took. Implementations only print their result line at the
    # end, so buffering does not hide progress.
    local output total_seconds
    for ((i = 1; i <= num_times; i++)); do
        output="$($TIME_CMD -f 'total: %es memory: %Mk' $cmd "$@" 2>&1)"

        if [ -z "$outfile" ]; then
            printf '%s\n' "$output" | awk '{print "\t" $0}'
        else
            printf '%s\n' "$output" | awk '{print "\t" $0}' | tee -a "$outfile"
        fi

        # GNU time always prints its summary last; take the final matching line
        # in case an implementation happens to print "total: ..." itself.
        total_seconds="$(printf '%s\n' "$output" | awk '
            /^total: [0-9.]+s / { v = $2 }
            END { if (v != "") sub(/s$/, "", v); print v }')"

        # Stop repeating once a single run is already slow. The remaining
        # samples would dominate the total suite time without improving the
        # result: scripts/extract_results.py averages whatever samples it finds, and
        # only needs one "Processing time" line per dataset section.
        if ((i < num_times)) && ((long_run_threshold_seconds > 0)) &&
            [ -n "$total_seconds" ] &&
            awk -v t="$total_seconds" -v limit="$long_run_threshold_seconds" \
                'BEGIN { exit !(t > limit) }'; then
            echo -e "\t(skipped $((num_times - i)) remaining run(s): took ${total_seconds}s, over the ${long_run_threshold_seconds}s limit)" >&2
            break
        fi
    done

    if [ -n "$outfile" ]; then
        # fail here (instead of much later, at the results copy) if the file the
        # benchmark should have written is not where the caller expects it
        if [ ! -s "$outfile" ]; then
            echo "Error: no results were written to $outfile" >&2
            return 1
        fi
    fi
}

run_ada() {
    echo "Running Ada" &&
        cd "$ROOT_DIR/implementations/ada" &&
        alr build --release &&
        run_command "Ada" $runs ./bin/main &&
        check_output "related_posts_ada.json"
}

run_ultra() {
    echo "Running Ultra" &&
        cd "$ROOT_DIR/implementations/ultra" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            ultrac build --native main.ultra -o related
        fi &&
        run_command "Ultra" $runs ./related &&
        check_output "related_posts_ultra.json"
}

run_osprey() {
    echo "Running Osprey" &&
        cd "$ROOT_DIR/implementations/osprey" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            osprey related.osp --compile -o related
        fi &&
        run_command "Osprey" $runs ./related &&
        check_output "related_posts_osprey.json"
}

run_foundation() {
    echo "Running Foundation" &&
        cd "$ROOT_DIR/implementations/foundation" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            foundationc build main.fn -o related
        fi &&
        run_command "Foundation" $runs ./related &&
        check_output "related_posts_foundation.json"
}

run_rul() {
    echo "Running Rul" &&
        cd "$ROOT_DIR/implementations/rul" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            rul build --optimize -o related main.rul
        fi &&
        run_command "Rul" $runs ./related &&
        check_output "related_posts_rul.json"
}

run_go() {
    echo "Running Go" &&
        cd "$ROOT_DIR/implementations/go" &&
        go build &&
        run_command "Go" $runs ./related &&
        check_output "related_posts_go.json"
}

run_go_concurrent() {
    echo "Running Go Concurrent" &&
        cd "$ROOT_DIR/implementations/go_con" &&
        go build &&
        run_command "Go Concurrent" $runs ./related_concurrent &&
        check_output "related_posts_go_con.json"
}

run_go_ho() {
    echo "Running Go HO" &&
        cd "$ROOT_DIR/implementations/go_ho" &&
        go build &&
        run_command "Go HO" $runs ./related_ho &&
        check_output "related_posts_go_ho.json"
}

run_c() {
    echo "Running C" &&
        cd "$ROOT_DIR/implementations/c" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            clang -O3 -std=c11 main.c -o related
        fi &&
        run_command "C" $runs ./related &&
        check_output "related_posts_c.json"
}

run_cpp() {
    echo "Running C++" &&
        cd "$ROOT_DIR/implementations/cpp" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            clang++ -O3 -std=c++20 -I./include main.cpp -o main
        fi &&
        run_command "C++" $runs ./main &&
        check_output "related_posts_cpp.json"
}

run_cpp_con() {
    echo "Running C++ Concurrent" &&
        cd "$ROOT_DIR/implementations/cpp" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            clang++ -std=c++20 -pthread -I./include -O3 main_con.cpp -o main_con
        fi &&
        run_command "C++ Concurrent" $runs ./main_con &&
        check_output "related_posts_cpp_con.json"
}

run_x86_asm() {
    echo "Running x86-64 Assembly" &&
        cd "$ROOT_DIR/implementations/x86_asm" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            g++ -O3 -std=c++20 main.cpp related_x86_64.S -o main
        fi &&
        run_command "x86-64 Assembly" $runs ./main &&
        check_output "related_posts_x86_asm.json"
}

run_rust() {
    echo "Running Rust" &&
        cd "$ROOT_DIR/implementations/rust" &&
        cargo build --release &&
        run_command "Rust" $runs ./target/release/rust &&
        check_output "related_posts_rust.json"
}

run_rust_con() {
    echo "Running Rust Rayon" &&
        cd "$ROOT_DIR/implementations/rust_con" &&
        cargo build --release &&
        run_command "Rust Concurrent" $runs ./target/release/rust_rayon &&
        check_output "related_posts_rust_con.json"

}

run_rust_ho() {
    echo "Running Rust HO" &&
        cd "$ROOT_DIR/implementations/rust_ho" &&
        cargo build --release &&
        run_command "Rust HO" $runs ./target/release/rust_ho &&
        check_output "related_posts_rust_ho.json"
}

run_python() {
    echo "Running Python" &&
        cd "$ROOT_DIR/implementations/python" &&
        if [ ! -d "venv" ]; then
            python3 -m venv venv
        fi &&
        source venv/bin/activate &&
        run_command "Python" $slow_lang_runs python3 ./related.py &&
        deactivate &&
        check_output "related_posts_python.json"

}

run_pypy() {
    echo "Running PyPy" &&
        cd "$ROOT_DIR/implementations/python" &&
        if [ ! -d "venv" ]; then
            python3 -m venv venv
        fi &&
        source venv/bin/activate &&
        run_command "Pypy" $runs pypy3 ./related.py &&
        deactivate &&
        check_output "related_posts_python.json"

}

run_python_np() {
    echo "Running Numpy" &&
        cd "$ROOT_DIR/implementations/python" &&
        if [ ! -d "venv" ]; then
            python3 -m venv venv
        fi &&
        source venv/bin/activate &&
        (pip freeze | grep scipy) || pip install -r requirements.txt &&
        run_command "Numpy" $slow_lang_runs python3 ./related_np.py &&
        deactivate &&
        check_output "related_posts_python_np.json"

}

run_python_numba() {
    echo "Running Numba" &&
        cd "$ROOT_DIR/implementations/python" &&
        if [ ! -d "venv" ]; then
            python3 -m venv venv
        fi &&
        source venv/bin/activate &&
        (pip freeze | grep numba) || pip install -r requirements.txt &&
        run_command "Numba" $slow_lang_runs python3 ./related_numba.py &&
        deactivate &&
        check_output "related_posts_python_numba.json"

}

run_python_numba_con() {
    echo "Running Numba Concurrent" &&
        cd "$ROOT_DIR/implementations/python" &&
        if [ ! -d "venv" ]; then
            python3 -m venv venv
        fi &&
        source venv/bin/activate &&
        (pip freeze | grep numba) || pip install -r requirements.txt &&
        run_command "Numba Concurrent" $slow_lang_runs python3 ./related_numba_con.py &&
        deactivate &&
        check_output "related_posts_python_numba_con.json"

}

run_crystal() {
    echo "Running Crystal" &&
        cd "$ROOT_DIR/implementations/crystal" &&
        crystal build --release src/crystal.cr &&
        run_command "Crystal" $runs ./crystal &&
        check_output "related_posts_cr.json"
}

run_zig() {
    echo "Running Zig" &&
        cd "$ROOT_DIR/implementations/zig" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            zig build-exe -lc -O ReleaseSafe main.zig
        fi &&
        run_command "Zig" $runs ./main &&
        check_output "related_posts_zig.json"
}

run_zig_fast() {
    echo "Running Zig Fast" &&
        cd "$ROOT_DIR/implementations/zig" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            zig build-exe -lc -O ReleaseFast main.zig
        fi &&
        run_command "Zig Fast" $runs ./main &&
        check_output "related_posts_zig.json"
}


run_zig_con() {
    echo "Running Zig" &&
        cd "$ROOT_DIR/implementations/zig_con" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            zig build-exe -O ReleaseSafe main.zig
        fi &&
        run_command "Zig Concurrent" $runs ./main &&
        check_output "related_posts_zig_con.json"
}


run_zig_con_fast() {
    echo "Running Zig" &&
        cd "$ROOT_DIR/implementations/zig_con" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            zig build-exe -O ReleaseFast main.zig
        fi &&
        run_command "Zig Concurrent" $runs ./main &&
        check_output "related_posts_zig_con.json"
}


run_julia() {
    echo "Running Julia" &&
        cd "$ROOT_DIR/implementations/julia" &&
        julia -e 'using Pkg; Pkg.activate("Related"); Pkg.instantiate()' &&
        run_command "Julia" $runs julia --startup-file=no --project=Related -e "using Related; main()" &&
        check_output "related_posts_julia.json"
}

run_julia_highly_optimized() {
    echo "Running Julia Highly Optimized" &&
        cd "$ROOT_DIR/implementations/julia_highly_optimized" &&
        julia -e 'using Pkg; Pkg.activate("RelatedHO"); Pkg.instantiate()' &&
        run_command "Julia HO" $runs julia --startup-file=no --project=RelatedHO -e "using RelatedHO; main()" &&
        check_output "related_posts_julia_highly_optimized.json"
}

run_julia_con() {
    echo "Running Julia Concurrent" &&
        cd "$ROOT_DIR/implementations/julia_con" &&
        julia -e 'using Pkg; Pkg.activate("RelatedCon"); Pkg.instantiate()' &&
        run_command "Julia Concurrent" $runs julia --threads=auto --startup-file=no --project=RelatedCon -e "using RelatedCon; main()" &&
        check_output "related_posts_julia_con.json"
}

run_odin() {
    echo "Running Odin" &&
        cd "$ROOT_DIR/implementations/odin" &&
        odin build . -o:aggressive -out:./related &&
        run_command "Odin" $runs ./related &&
        check_output "related_posts_odin.json"
}

run_c3() {
    echo "Running c3" &&
        cd "$ROOT_DIR/implementations/c3" &&
        c3c compile related.c3 json.c3 -O3 &&
        run_command "c3" $runs ./related &&
        check_output "related_posts_c3.json"
}

run_vlang() {
    echo "Running Vlang" &&
        cd "$ROOT_DIR/implementations/v" &&
        v -prod -skip-unused related.v &&
        run_command "Vlang" $runs ./related &&
        check_output "related_posts_v.json"
}

run_jq() {
    # run once as it's very slow. ~50s
    echo "Running jq" &&
        cd "$ROOT_DIR/implementations/jq" &&
        run_command "JQ" $slow_lang_runs sh -c 'jq -c -f ./related.jq ../../posts.json > ../../related_posts_jq.json' &&
        check_output "related_posts_jq.json"

}

run_dart() {
    echo "Running Dart VM" &&
        cd "$ROOT_DIR/implementations/dart" &&
        run_command "Dart VM" $runs dart related.dart &&
        check_output "related_posts_dart.json"
}

run_dart_aot() {
    echo "Running Dart AOT" &&
        cd "$ROOT_DIR/implementations/dart" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            dart compile exe related.dart -o related
        fi &&
        run_command "Dart AOT" $runs ./related &&
        check_output "related_posts_dart.json"
}

run_swift() {
    echo "Running Swift" &&
        cd "$ROOT_DIR/implementations/swift" &&
        swift build -c release &&
        run_command "Swift" $runs ./.build/release/related &&
        check_output "related_posts_swift.json"
}

run_swift_con() {
    echo "Running Swift Concurrent" &&
        cd "$ROOT_DIR/implementations/swift_con" &&
        swift build -c release &&
        run_command "Swift Concurrent" $runs ./.build/release/related &&
        check_output "related_posts_swift_con.json"
}

run_arturo() {
    echo "Running Arturo" &&
        cd "$ROOT_DIR/implementations/arturo" &&
        run_command "Arturo" $runs arturo related.art &&
        check_output "related_posts_arturo.json"
}

run_js() {
    echo "Running $1" &&
        cd "$ROOT_DIR/implementations/js" &&
        title=$(echo "$1" | sed 's/\b\(.\)/\u\1/g') &&
        if [ "$1" = "deno" ]; then
            run_command "JS ($title)" $runs deno run --allow-read --allow-write deno.js
        else
            run_command "JS ($title)" $runs $1 $1.js
        fi &&
        check_output "related_posts_$1.json"
}

run_bun_native() {
    echo "Running JS (Bun Native)" &&
        cd "$ROOT_DIR/implementations/js" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            bun compile ./bun_native.js --outfile ./related_bun_native
        fi &&
        run_command "JS (Bun Native)" $runs ./related_bun_native &&
        check_output "related_posts_bun_native.json"
}

run_bun_native_ts() {
    echo "Running TypeScript (Bun Native)" &&
        cd "$ROOT_DIR/implementations/ts" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            bun compile ./bun_native.ts --outfile ./related_bun_native_ts
        fi &&
        run_command "TypeScript (Bun Native)" $runs ./related_bun_native_ts &&
        check_output "related_posts_bun_native_ts.json"
}

run_perry() {
    echo "Running TypeScript (Perry)" &&
        cd "$ROOT_DIR/implementations/ts" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            perry compile ./perry.ts -o ./perry_bin
        fi &&
        run_command "TypeScript (Perry)" $runs ./perry_bin &&
        check_output "related_posts_perry.json"
}

run_scriptc() {
    echo "Running TypeScript (scriptc)" &&
        cd "$ROOT_DIR/implementations/ts" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            scriptc build ./scriptc.ts -o ./related_scriptc
        fi &&
        run_command "TypeScript (scriptc)" $runs ./related_scriptc &&
        check_output "related_posts_scriptc.json"
}

run_fortran() {
    echo "Running Fortran" &&
        cd "$ROOT_DIR/implementations/fortran" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            gfortran -O3 -ffree-line-length-none -I/usr/local/include \
                -L/usr/local/lib related.f90 -ljsonfortran -o related
        fi &&
        run_command "Fortran" $runs ./related &&
        check_output "related_posts_fortran.json"
}

run_hare() {
    echo "Running Hare" &&
        cd "$ROOT_DIR/implementations/hare" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            hare build -R -o related ./related.ha
        fi &&
        run_command "Hare" $runs ./related &&
        check_output "related_posts_hare.json"
}

run_goose() {
    echo "Running Goose" &&
        cd "$ROOT_DIR/implementations/goose" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            goose build -o related related.goose
        fi &&
        run_command "Goose" $runs ./related &&
        check_output "related_posts_goose.json"
}

run_moonbit() {
    echo "Running MoonBit" &&
        cd "$ROOT_DIR/implementations/moonbit" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            moon build --target native --release &&
                cp _build/native/release/build/main/main.exe ./related
        fi &&
        run_command "MoonBit" $runs ./related &&
        check_output "related_posts_moonbit.json"
}

run_kova() {
    echo "Running Kova" &&
        cd "$ROOT_DIR/implementations/kova" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            kova build --release --out-dir=. >/dev/null
        fi &&
        run_command "Kova" $runs ./related &&
        check_output "related_posts_kova.json"
}

run_blood() {
    echo "Running Blood" &&
        cd "$ROOT_DIR/implementations/blood" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            BLOOD_CPU=generic blood build --release --opt 3 related.main -o related
        fi &&
        run_command "Blood" $runs ./related &&
        check_output "related_posts_blood.json"
}

run_blood_con() {
    echo "Running Blood Concurrent" &&
        cd "$ROOT_DIR/implementations/blood_con" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            BLOOD_CPU=generic blood build --release --opt 3 related.main -o related
        fi &&
        run_command "Blood Concurrent" $runs ./related &&
        check_output "related_posts_blood_con.json"
}

run_nax() {
    echo "Running Nax" &&
        cd "$ROOT_DIR/implementations/nax" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            nax build ./related.n -o ./related
        fi &&
        run_command "Nax" $runs ./related &&
        check_output "related_posts_nax.json"
}

run_haxe() {
    echo "Running Haxe" &&
        cd "$ROOT_DIR/implementations/haxe" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            haxe build.hxml
        fi &&
        run_command "Haxe" $runs ./bin/Main &&
        check_output "related_posts_haxe.json"
}

run_gleam() {
    echo "Running Gleam" &&
        cd "$ROOT_DIR/implementations/gleam" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            gleam deps download &&
                gleam build
        fi &&
        run_command "Gleam" $runs env ERL_LIBS=build/dev/erlang erl -noshell \
            -eval 'related:main(), halt(0).' &&
        check_output "related_posts_gleam.json"
}

run_mojo() {
    echo "Running Mojo" &&
        cd "$ROOT_DIR/implementations/mojo" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            mojo build -o related main.mojo
        fi &&
        run_command "Mojo" $runs ./related &&
        check_output "related_posts_mojo.json"
}

run_flix() {
    echo "Running Flix" &&
        cd "$ROOT_DIR/implementations/flix" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            java -jar /opt/flix.jar build-jar
        fi &&
        run_command "Flix" $runs java -jar ./artifact/flix.jar &&
        check_output "related_posts_flix.json"
}

run_java() {
    VM_OPTIONS="-XX:+UseSerialGC"
    echo "Running Java (JIT)" &&
        cd "$ROOT_DIR/implementations/java" &&
        java -version &&
        mvn -q -B -Pjvm clean package &&
        run_command "Java (JIT)" $runs java $VM_OPTIONS -jar ./target/main.jar &&
        check_output "related_posts_java.json"
}

# weirdly slower, need to investigate
run_java_con() {
    VM_OPTIONS="-XX:+UseSerialGC"
    echo "Running Java (JIT)" &&
        cd "$ROOT_DIR/implementations/java" &&
        java -version &&
        mvn -q -B -Pjvm_con clean package &&
        run_command "Java Concurrent (JIT)" $runs java $VM_OPTIONS -jar ./target/main.jar &&
        check_output "related_posts_java_con.json"

}

run_java_graal() {
    export JAVA_HOME="$GRAALVM_HOME"
    echo "Running Java (GraalVM)" &&
        cd "$ROOT_DIR/implementations/java" &&
        java -version &&
        mvn -q -B clean package &&
        mvn -q -B -Pnative,pgo package &&
        run_command "Java (GraalVM)" $runs ./target/related &&
        check_output "related_posts_java.json"

}

run_java_graal_con() {
    echo "Running Java (GraalVM) Concurrent" &&
        cd "$ROOT_DIR/implementations/java" &&
        java -version &&
        mvn -q -B -Pnative,pgo,parallel clean package &&
        run_command "Java (GraalVM) Concurrent" $runs ./target/related &&
        check_output "related_posts_java_con.json"

}

# nimble 0.24 (what Arch ships now) no longer passes --path for released
# dependencies during "nimble build", so the build fails on `import pkg/xxhash`.
# Compile against the packages nimble installed instead, and fall back to nimble
# if they are not there (older nimble).
build_nim_related() {
    local root="$HOME/.nimble/pkgs2" pkg dir
    local args=()
    for pkg in jsony decimal xxhash nint128; do
        dir="$(ls -d "$root/$pkg-"* 2>/dev/null | head -1)"
        if [ -n "$dir" ]; then
            args+=("--path:$dir")
        fi
    done
    if [ ${#args[@]} -ge 2 ]; then
        nim c -d:release --cc:clang -d:NimblePkgVersion=0.1.0 --noNimblePath \
            "${args[@]}" --path:src -o:related src/related.nim
    else
        nimble --verbose build -d:release --cc:clang
    fi
}

run_nim() {
    echo "Running Nim" &&
        cd "$ROOT_DIR/implementations/nim" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            nimble -y install -d &&
                build_nim_related
        fi &&
        run_command "Nim" $runs ./related &&
        check_output "related_posts_nim.json"
}

run_nim_con() {
    echo "Running Nim Concurrent" &&
        cd "$ROOT_DIR/implementations/nim_con" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            nimble -y install -d &&
                ./build.sh clang
        fi &&
        run_command "Nim Concurrent" $runs ./build/related_con &&
        check_output "related_posts_nim_con.json"
}

run_fsharp() {
    echo "Running FSharp (JIT)" &&
        cd "$ROOT_DIR/implementations/fsharp/jit" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            dotnet restore &&
                dotnet publish -c release
        fi &&
        run_command "F# (JIT)" $runs ./bin/release/net10.0/fsharp_jit &&
        check_output "related_posts_fsharp_jit.json"
}

run_fsharp_aot() {
    echo "Running FSharp (AOT)" &&
        cd "$ROOT_DIR/implementations/fsharp/aot" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            dotnet restore &&
                dotnet publish -c release --self-contained -p PublishAot=true -o "bin/release/net10.0/aot"
        fi &&
        run_command "F# (AOT)" $runs ./bin/release/net10.0/aot/fsharp_aot &&
        check_output "related_posts_fsharp_aot.json"
}

run_fsharp_con() {
    echo "Running FSharp Concurrent" &&
        cd "$ROOT_DIR/implementations/fsharp_con" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            dotnet restore &&
                dotnet publish -c release
        fi &&
        run_command "F# Concurrent" $runs ./bin/release/net10.0/fsharp_con &&
        check_output "related_posts_fsharp_con.json"
}

run_fsharp_con_aot() {
    echo "Running FSharp Concurrent (AOT)" &&
        cd "$ROOT_DIR/implementations/fsharp_con" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            dotnet restore &&
                dotnet publish -c release --self-contained -p PublishAot=true -o "bin/release/net10.0/aot"
        fi &&
        run_command "F# Concurrent (AOT)" $runs ./bin/release/net10.0/aot/fsharp_con &&
        check_output "related_posts_fsharp_con.json"
}

run_csharp() {
    echo "Running CSharp (JIT)" &&
        cd "$ROOT_DIR/implementations/csharp" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            dotnet publish -c release --self-contained -o "bin/release/net10.0/jit"
        fi &&
        run_command "C# (JIT)" $runs ./bin/release/net10.0/jit/related &&
        check_output "related_posts_csharp.json"
}

run_csharp_aot() {
    echo "Running CSharp (AOT)" &&
        cd "$ROOT_DIR/implementations/csharp" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            dotnet publish -c release --self-contained -p PublishAot=true -o "bin/release/net10.0/aot"
        fi &&
        run_command "C# (AOT)" $runs ./bin/release/net10.0/aot/related &&
        check_output "related_posts_csharp.json"
}

run_csharp_con() {
    echo "Running CSharp Concurrent (JIT)" &&
        cd "$ROOT_DIR/implementations/csharp_con" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            dotnet publish -c release --self-contained -o "bin/release/net10.0/jit"
        fi &&
        run_command "C# Concurrent (JIT)" $runs ./bin/release/net10.0/jit/related &&
        check_output "related_posts_csharp_con.json"
}

run_csharp_con_aot() {
    echo "Running CSharp Concurrent (AOT)" &&
        cd "$ROOT_DIR/implementations/csharp_con" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            dotnet publish -c release --self-contained -p PublishAot=true -o "bin/release/net10.0/aot"
        fi &&
        run_command "C# Concurrent (AOT)" 1 ./bin/release/net10.0/aot/related &&
        check_output "related_posts_csharp_con.json"
}

run_luajit() {
    echo "Running LuaJIT" &&
        cd "$ROOT_DIR/implementations/lua" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            # No --lua-version: Debian's luarocks is version-pinned, and that flag
            # loses the include path ("Failed finding Lua header files" even with
            # liblua5.1-0-dev present). The image's luarocks already targets Lua
            # 5.1, and LuaJIT loads the rock it installs.
            sudo luarocks install luasocket
        fi &&
        run_command "LuaJIT" $runs luajit only_lua.lua &&
        check_output "related_posts_lua.json"

}

run_luajit_jit_off() {
    echo "Running LuaJIT (JIT OFF)" &&
        cd "$ROOT_DIR/implementations/lua" &&
        if [ -z "$appendToFile" ]; then # subsequent runs
            # see run_luajit: no --lua-version on Debian's version-pinned luarocks
            sudo luarocks install luasocket
        fi &&
        run_command "LuaJIT (JIT OFF)" $slow_lang_runs luajit -joff only_lua.lua &&
        check_output "related_posts_lua.json"
}

run_lua() {
    echo "Running Lua" &&
        sudo luarocks install luasocket &&
        cd "$ROOT_DIR/implementations/lua" &&
        run_command "Lua" $slow_lang_runs lua only_lua.lua &&
        check_output "related_posts_lua.json"
}

run_ocaml() {
    echo "Running Ocaml" &&
        cd "$ROOT_DIR/implementations/ocaml" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            opam install . --deps-only -y &&
                opam exec -- dune build
        fi &&
        run_command "Ocaml" $runs ./_build/default/bin/main.exe &&
        check_output "related_posts_ocaml.json"
}

run_haskell() {
    echo "Running Haskell" &&
        cd "$ROOT_DIR/implementations/haskell" &&
        cabal build &&
        run_command "Haskell" $runs "$(cabal list-bin related-post-gen)" &&
        check_output "related_posts_haskell.json"
}

run_d() (
    echo "Running D" &&
        cd "$ROOT_DIR/implementations/d" &&
        dub build --build=release &&
        run_command "D" $runs ./related &&
        check_output "related_posts_d.json"
)

run_d_v2() (
    echo "Running D v2" &&
        cd "$ROOT_DIR/implementations/d_v2" &&
        dub build --build=release &&
        run_command "D (v2)" $runs ./related &&
        check_output "related_posts_d2.json"
)

run_d_optimized() {
    echo "Running D Highly optimized" &&
        cd "$ROOT_DIR/implementations/d_highly_optimized" &&
        dub build --build=release &&
        run_command "D HO" $runs ./related &&
        check_output "related_posts_d_optimized.json"
}

run_d_con() {
    echo "Running D Concurrent" &&
        cd "$ROOT_DIR/implementations/d_con" &&
        dub build --build=release &&
        run_command "D Concurrent" $runs ./related_concurrent &&
        check_output "related_posts_d_con.json"
}

run_d_con_v2() {
    echo "Running D Concurrent (v2)" &&
        cd "$ROOT_DIR/implementations/d_con_v2" &&
        dub build --build=release &&
        run_command "D Concurrent (v2)" $runs ./related_concurrent &&
        check_output "related_posts_d_con_v2.json"
}

run_erlang() {
    echo "Running Erlang" &&
        cd "$ROOT_DIR/implementations/erlang" &&
        rebar3 escriptize &&
        run_command "Erlang" $slow_lang_runs ./_build/default/bin/related_erl &&
        check_output "related_posts_erlang.json"
}

run_common_lisp_sbcl() {
    echo "Running Common Lisp (SBCL)" &&
        cd "$ROOT_DIR/implementations/common-lisp" &&
        sbcl --control-stack-size 10 --non-interactive --load related.lisp
    run_command "Common Lisp (SBCL)" $slow_lang_runs ./related &&
        check_output "related-cl.json"
}

run_clojure() {
    echo "Running Clojure" &&
        cd "$ROOT_DIR/implementations/clojure" &&
        lein uberjar &&
        run_command "Clojure" $runs java -jar ./target/related.jar &&
        check_output "related_posts_clj.json"
}

run_ruby() {
    echo "Running ruby" &&
        cd "$ROOT_DIR/implementations/ruby" &&
        run_command "Ruby" $slow_lang_runs ruby related.rb &&
        check_output "related_posts_ruby.json"
}

run_php() {
    echo "Running PHP" &&
        cd "$ROOT_DIR/implementations/php" &&
        run_command "PHP" $slow_lang_runs php ./related.php &&
        check_output "related_posts_php.json"
}

run_dascript() {
    echo "Running daScript (interpreted)" &&
        cd "$ROOT_DIR/implementations/dascript" &&
        run_command "daScript (interpreted)" $slow_lang_runs das related.das &&
        check_output "related_posts_dascript.json"
}

run_racket() {
    echo "Running Racket" &&
        cd "$ROOT_DIR/implementations/racket" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            raco pkg install --auto --name related --no-docs --skip-installed &&
                raco make related.rkt
        fi &&
        run_command "Racket" $runs racket related.rkt &&
        check_output "related_posts_racket.json"
}

run_typed_racket() {
    echo "Running Typed Racket" &&
        cd "$ROOT_DIR/implementations/racket" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            raco pkg install --auto --name related --no-docs --skip-installed &&
                raco make typed/related.rkt
        fi &&
        run_command "Typed Racket" $runs racket typed/related.rkt &&
        check_output "related_posts_typed_racket.json"
}

run_lobster_jit() {
    echo "Running Lobster (JIT)" &&
        cd "$ROOT_DIR/implementations/lobster" &&
        run_command "Lobster (JIT)" $slow_lang_runs lobster related.lobster &&
        check_output "related_posts_lobster.json"
}

run_lobster_cpp() {
    lobster_bin=$(which lobster)

    if [ -z "$lobster_bin" ]; then
        echo "Error: Lobster binary not found in PATH."
        return 1
    fi

    lobster_git_dir=$(dirname "$(dirname "$lobster_bin")")

    current_directory="$ROOT_DIR"

    echo "Running Lobster (C++ Backend)" &&
        cp "$ROOT_DIR/implementations/lobster" "$lobster_git_dir/lobster" -r --force &&
        cd "$lobster_git_dir" &&
        lobster --cpp lobster/related.lobster &&
        cd dev &&
        cmake -DCMAKE_BUILD_TYPE=Release -DLOBSTER_ENGINE=OFF -DLOBSTER_TOCPP=ON && make -j8 &&
        cd "$current_directory" &&
        cd "$ROOT_DIR/implementations/lobster" &&
        run_command "Lobster (C++)" $runs compiled_lobster &&
        check_output "related_posts_lobster.json"
}

run_scala_native() {
    echo "Running Scala Native" &&
        cd "$ROOT_DIR/implementations/scala_native" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            sbt nativeLink
        fi &&
        scala_version=$(ls -d target/*/ | grep -o 'scala-[^/]*' | head -1) &&
        run_command "Scala Native" $runs ./target/$scala_version/scala_native-out &&
        check_output "related_posts_scala.json"
}

run_r() {
    echo "Running R" &&
        cd "$ROOT_DIR/implementations/r" &&
        run_command "R" $slow_lang_runs Rscript -e 'source("related.R", echo=FALSE, print.eval=FALSE)' &&
        cp related_posts_r.json ../../related_posts_r.json &&
        check_output "related_posts_r.json"
}

run_r_tabulate() {
    echo "Running R (tabulate)" &&
        cd "$ROOT_DIR/implementations/r" &&
        run_command "R (tabulate)" $slow_lang_runs Rscript ./related_tabulate.R &&
        check_output "related_posts_r.json"
}

run_inko() {
    echo "Running Inko" &&
        cd "$ROOT_DIR/implementations/inko" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            inko build --opt aggressive
        fi &&
        run_command "Inko" $slow_lang_runs ./build/aggressive/main &&
        check_output "related_posts_inko.json"
}

run_neat() {
    echo "Running Neat" &&
        cd "$ROOT_DIR/implementations/neat" &&
        neat -optimize related.nt &&
        run_command "Neat" $runs ./related &&
        check_output "related_posts_neat.json"
}

run_copper() {
    echo "Running Copper" &&
        cd "$ROOT_DIR/implementations/copper" &&
        if [ -z "$appendToFile" ]; then # only build on 5k run
            copper -o related ./related.co
        fi &&
        run_command "Copper" $runs ./related &&
        check_output "related_posts_copper.json"
}

check_output() {
    cd "$ROOT_DIR"

    # only check output if we're not appending to a file. ie: 1st round
    if [ -z "$appendToFile" ]; then
        echo "Checking output" &&
            python3 scripts/verify.py "$1"
    fi
}

if [ "$first_arg" = "go" ]; then

    run_go

elif [ "$first_arg" = "go_con" ]; then

    run_go_concurrent

elif [ "$first_arg" = "go_ho" ]; then

    run_go_ho

elif [ "$first_arg" = "c" ]; then

    run_c

elif [ "$first_arg" = "cpp" ]; then

    run_cpp

elif [ "$first_arg" = "cpp_con" ]; then

    run_cpp_con

elif [ "$first_arg" = "x86_asm" ]; then

    run_x86_asm

elif [ "$first_arg" = "rust" ]; then

    run_rust

elif [ "$first_arg" = "rust_con" ]; then

    run_rust_con

elif [ "$first_arg" = "rust_ho" ]; then

    run_rust_ho

elif [ "$first_arg" = "py" ]; then

    run_python

elif [ "$first_arg" = "pypy" ]; then

    run_pypy

elif [ "$first_arg" = "numpy" ]; then

    run_python_np

elif [ "$first_arg" = "numba" ]; then

    run_python_numba

elif [ "$first_arg" = "numba_con" ]; then

    run_python_numba_con

elif [ "$first_arg" = "cr" ]; then

    run_crystal

elif [ "$first_arg" = "zig" ]; then

    run_zig

elif [ "$first_arg" = "zig_fast" ]; then

    run_zig_fast

elif [ "$first_arg" = "zig_con" ]; then

    run_zig_con

elif [ "$first_arg" = "zig_con_fast" ]; then

    run_zig_con_fast

elif [ "$first_arg" = "julia" ]; then

    run_julia

elif [ "$first_arg" = "julia_highly_optimized" ]; then

    run_julia_highly_optimized

elif [ "$first_arg" = "julia_con" ]; then

    run_julia_con

elif [ "$first_arg" = "odin" ]; then

    run_odin

elif [ "$first_arg" = "c3" ]; then

    run_c3

elif [ "$first_arg" = "jq" ]; then

    run_jq

elif [ "$first_arg" = "v" ]; then

    run_vlang

elif [ "$first_arg" = "dart" ]; then

    run_dart

elif [ "$first_arg" = "dart_aot" ]; then

    run_dart_aot

elif [ "$first_arg" = "swift" ]; then

    run_swift

elif [ "$first_arg" = "art" ]; then

    run_arturo

elif [ "$first_arg" = "swift_con" ]; then

    run_swift_con

elif [ "$first_arg" = "node" ]; then

    run_js "node"

elif [ "$first_arg" = "bun" ]; then

    run_js "bun"

elif [ "$first_arg" = "bun_native" ]; then

    run_bun_native

elif [ "$first_arg" = "bun_native_ts" ]; then

    run_bun_native_ts

elif [ "$first_arg" = "deno" ]; then

    run_js "deno"

elif [ "$first_arg" = "perry" ]; then

    run_perry

elif [ "$first_arg" = "scriptc" ]; then

    run_scriptc

elif [ "$first_arg" = "fortran" ]; then

    run_fortran

elif [ "$first_arg" = "hare" ]; then

    run_hare

elif [ "$first_arg" = "goose" ]; then

    run_goose

elif [ "$first_arg" = "moonbit" ]; then

    run_moonbit

elif [ "$first_arg" = "kova" ]; then

    run_kova

elif [ "$first_arg" = "blood" ]; then

    run_blood

elif [ "$first_arg" = "blood_con" ]; then

    run_blood_con

elif [ "$first_arg" = "nax" ]; then

    run_nax

elif [ "$first_arg" = "haxe" ]; then

    run_haxe

elif [ "$first_arg" = "gleam" ]; then

    run_gleam

elif [ "$first_arg" = "mojo" ]; then

    run_mojo

elif [ "$first_arg" = "flix" ]; then

    run_flix

elif [ "$first_arg" = "java" ]; then

    run_java

elif [ "$first_arg" = "java_con" ]; then

    run_java_con

elif [ "$first_arg" = "java_graal" ]; then

    run_java_graal

elif [ "$first_arg" = "java_graal_con" ]; then

    run_java_graal_con

elif [ "$first_arg" = "nim" ]; then

    run_nim

elif [ "$first_arg" = "nim_con" ]; then

    run_nim_con

elif [ "$first_arg" = "fsharp" ]; then

    run_fsharp

elif [ "$first_arg" = "fsharp_aot" ]; then

    run_fsharp_aot

elif [ "$first_arg" = "csharp" ]; then

    run_csharp

elif [ "$first_arg" = "csharp_aot" ]; then

    run_csharp_aot

elif [ "$first_arg" = "csharp_con" ]; then

    run_csharp_con

elif [ "$first_arg" = "csharp_con_aot" ]; then

    run_csharp_con_aot

elif [ "$first_arg" = "fsharp_con" ]; then

    run_fsharp_con

elif [ "$first_arg" = "fsharp_con_aot" ]; then

    run_fsharp_con_aot

elif [ "$first_arg" = "luajit" ]; then

    run_luajit

elif [ "$first_arg" = "luajit_off" ]; then

    run_luajit_jit_off

elif [ "$first_arg" = "lua" ]; then

    run_lua

elif [ "$first_arg" = "ocaml" ]; then

    run_ocaml

elif [ "$first_arg" = "haskell" ]; then

    run_haskell

elif [ "$first_arg" = "d" ]; then

    run_d

elif [ "$first_arg" = "d2" ]; then

    run_d_v2

elif [ "$first_arg" = "d_optimized" ]; then

    run_d_optimized

elif [ "$first_arg" = "d_con" ]; then

    run_d_con

elif [ "$first_arg" = "d_con_v2" ]; then

    run_d_con_v2

elif [ "$first_arg" = "erlang" ]; then

    run_erlang

elif [ "$first_arg" = "cl" ]; then

    run_common_lisp_sbcl

elif [ "$first_arg" = "clj" ]; then

    run_clojure

elif [ "$first_arg" = "ruby" ]; then

    run_ruby

elif [ "$first_arg" = "php" ]; then

    run_php

elif [ "$first_arg" = "dascript" ]; then

    run_dascript

elif [ "$first_arg" = "racket" ]; then

    run_racket

elif [ "$first_arg" = "typed_racket" ]; then

    run_typed_racket

elif [ "$first_arg" = "lobster" ]; then

    run_lobster_jit

elif [ "$first_arg" = "lobster_cpp" ]; then

    run_lobster_cpp

elif [ "$first_arg" = "scala_native" ]; then

    run_scala_native

elif [ "$first_arg" = "r" ]; then

    run_r

elif [ "$first_arg" = "r_tabulate" ]; then

    run_r_tabulate

elif [ "$first_arg" = "inko" ]; then

    run_inko

elif [ "$first_arg" = "neat" ]; then

    run_neat

elif [ "$first_arg" = "copper" ]; then

    run_copper

elif [ "$first_arg" = "ada" ]; then

    run_ada

elif [ "$first_arg" = "ultra" ]; then

    run_ultra

elif [ "$first_arg" = "osprey" ]; then

    run_osprey

elif [ "$first_arg" = "foundation" ]; then

    run_foundation

elif [ "$first_arg" = "rul" ]; then

    run_rul

elif [ "$first_arg" = "all" ]; then

    echo -e "Running all\n" &&
        run_go || echo -e "\n" &&
        run_go_concurrent || echo -e "\n" &&
        run_go_ho || echo -e "\n" &&
        run_rust || echo -e "\n" &&
        run_rust_con || echo -e "\n" &&
        run_d || echo -e "\n" &&
        run_d_v2 || echo -e "\n" &&
        run_d_optimized || echo -e "\n" &&
        run_d_con || echo -e "\n" &&
        run_c || echo -e "\n" &&
        run_cpp || echo -e "\n" &&
        run_cpp_con || echo -e "\n" &&
        run_x86_asm || echo -e "\n" &&
        run_python || echo -e "\n" &&
        run_pypy || echo -e "\n" &&
        run_python_np || echo -e "\n" &&
        run_python_numba_con || echo -e "\n" &&

        # run_python_numba || echo -e "\n" && break rules but very interesting
        run_crystal || echo -e "\n" &&
        run_zig || echo -e "\n" &&
        run_zig_fast || echo -e "\n" &&
        run_zig_con || echo -e "\n" &&
        run_zig_con_fast || echo -e "\n" &&
        run_julia || echo -e "\n" &&
        run_julia_highly_optimized || echo -e "\n" &&
        run_julia_con || echo -e "\n" &&
        run_odin || echo -e "\n" &&
        run_c3 || echo -e "\n" &&
        run_vlang || echo -e "\n" &&
        run_dart || echo -e "\n" &&
        run_dart_aot || echo -e "\n" &&
        run_swift || echo -e "\n" &&
        run_swift_con || echo -e "\n" &&
        run_js "node" || echo -e "\n" &&
        run_js "bun" || echo -e "\n" &&
        run_bun_native || echo -e "\n" &&
        run_bun_native_ts || echo -e "\n" &&
        run_js "deno" || echo -e "\n" &&
        run_perry || echo -e "\n" &&
        run_scriptc || echo -e "\n" &&
        run_fortran || echo -e "\n" &&
        run_hare || echo -e "\n" &&
        run_goose || echo -e "\n" &&
        run_moonbit || echo -e "\n" &&
        run_kova || echo -e "\n" &&
        run_blood || echo -e "\n" &&
        run_blood_con || echo -e "\n" &&
        run_nax || echo -e "\n" &&
        run_haxe || echo -e "\n" &&
        run_gleam || echo -e "\n" &&
        run_flix || echo -e "\n" &&
        run_java || echo -e "\n" &&
        run_java_con || echo -e "\n" &&
        run_java_graal || echo -e "\n" &&
        run_java_graal_con || echo -e "\n" &&
        run_nim || echo -e "\n" &&
        run_nim_con || echo -e "\n" &&
        run_fsharp || echo -e "\n" &&
        run_fsharp_aot || echo -e "\n" &&
        run_fsharp_con || echo -e "\n" &&
        run_fsharp_con_aot || echo -e "\n" &&
        run_csharp || echo -e "\n" &&
        run_csharp_aot || echo -e "\n" &&
        run_csharp_con || echo -e "\n" &&
        run_csharp_con_aot || echo -e "\n" &&
        run_luajit || echo -e "\n" &&
        run_luajit_jit_off || echo -e "\n" &&
        run_lua || echo -e "\n" &&
        run_ocaml || echo -e "\n" &&
        run_erlang || echo -e "\n" &&
        # run_ruby || echo -e "\n" && # too slow
        run_php || echo -e "\n" &&
        # run_dascript || echo -e "\n" && #not installed in docker
        run_racket || echo -e "\n" &&
        run_typed_racket || echo -e "\n" &&
        run_lobster_jit || echo -e "\n" &&
        run_lobster_cpp || echo -e "\n" &&
        run_scala_native || echo -e "\n" &&
        # run_inko || echo -e "\n" &&
        run_neat || echo -e "\n" &&
        run_copper || echo -e "\n" &&
        run_common_lisp_sbcl || echo -e "\n" &&
        run_r || echo -e "\n" &&
        run_r_tabulate || echo -e "\n" &&
        run_haskell || echo -e "\n" &&
        run_ultra || echo -e "\n" &&
        run_osprey || echo -e "\n" &&
        run_foundation || echo -e "\n" &&
        run_rul || echo -e "\n" &&
        echo -e "Finished running all\n"

elif [ "$first_arg" = "clean" ]; then

    echo "cleaning" &&
        cd "$ROOT_DIR/implementations/go" && rm -f related &&
        cd "$ROOT_DIR/implementations/go_con" && rm -f related_concurrent &&
        cd "$ROOT_DIR/implementations/go_ho" && rm -f related_ho &&
        cd "$ROOT_DIR/implementations/rust" && cargo clean &&
        cd "$ROOT_DIR/implementations/rust_con" && cargo clean &&
        cd "$ROOT_DIR/implementations/rust_ho" && cargo clean &&
        cd "$ROOT_DIR/implementations/c3" && rm -f related &&
        cd "$ROOT_DIR/implementations/d" && rm -f related &&
        cd "$ROOT_DIR/implementations/d_con" && rm -f related_concurrent &&
        cd "$ROOT_DIR/implementations/d_v2" && rm -f related &&
        cd "$ROOT_DIR/implementations/d_highly_optimized" && rm -f related &&
        cd "$ROOT_DIR/implementations/d_con_v2" && rm -f related_concurrent &&
        cd "$ROOT_DIR/implementations/c" && rm -f related &&
        cd "$ROOT_DIR/implementations/ultra" && rm -f related &&
        cd "$ROOT_DIR/implementations/osprey" && rm -f related &&
        cd "$ROOT_DIR/implementations/foundation" && rm -f related &&
        cd "$ROOT_DIR/implementations/rul" && rm -f related &&
        cd "$ROOT_DIR/implementations/erlang" && rm -rf _build/ rebar.lock &&
        cd "$ROOT_DIR/implementations/python" && rm -rf venv/ &&
        cd "$ROOT_DIR/implementations/swift" && swift package reset &&
        cd "$ROOT_DIR/implementations/swift_con" && swift package reset &&
        cd "$ROOT_DIR/implementations/zig" && rm -f main main.o &&
        cd "$ROOT_DIR/implementations/zig_con" && rm -f main main.o &&
        cd "$ROOT_DIR/implementations/ts" && rm -f perry_bin related_perry related_scriptc related_bun_native_ts &&
        cd "$ROOT_DIR/implementations/js" && rm -f related_bun_native &&
        cd "$ROOT_DIR/implementations/fortran" && rm -f related &&
        cd "$ROOT_DIR/implementations/hare" && rm -f related &&
        cd "$ROOT_DIR/implementations/goose" && rm -f related &&
        cd "$ROOT_DIR/implementations/moonbit" && rm -f related && rm -rf _build .mooncakes &&
        cd "$ROOT_DIR/implementations/kova" && rm -f related && rm -rf kova-out &&
        cd "$ROOT_DIR/implementations/blood" && rm -f related && rm -rf .blood &&
        cd "$ROOT_DIR/implementations/blood_con" && rm -f related && rm -rf .blood &&
        cd "$ROOT_DIR/implementations/nax" && rm -f related &&
        cd "$ROOT_DIR/implementations/haxe" && rm -rf bin &&
        cd "$ROOT_DIR/implementations/gleam" && rm -rf build erl_crash.dump &&
        cd "$ROOT_DIR/implementations/mojo" && rm -f related &&
        cd "$ROOT_DIR/implementations/flix" && rm -rf artifact build lib packages.lock &&
        cd "$ROOT_DIR/implementations/copper" && rm -f related &&
        cd "$ROOT_DIR/implementations/java" && mvn -q -B clean &&
        cd "$ROOT_DIR" &&
        rm -f related_*.json
else

    echo "Valid args: go | go_con | go_ho | c | rust | rust_con | d | d_con | r | py | numpy | erlang | cl | numba | numba_con | cr | zig_fast | zig_con | odin | c3 | jq | julia | julia_highly_optimized | julia_con | v | dart | swift | swift_con | node | bun | bun_native | bun_native_ts | deno | perry | scriptc | fortran | hare | goose | moonbit | kova | blood | blood_con | flix | nax | copper | haxe | gleam | mojo | java | java_graal | java_graal_con | nim | luajit | lua | fsharp | fsharp_aot | fsharp_con | csharp | csharp_aot | | php | dascript | ultra | osprey | foundation | rul | all | clean. Unknown argument: $first_arg"

fi

if [[ -n "$outfile" ]]; then
    outfile_size_after=0
    if [ -f "$outfile" ]; then
        outfile_size_after=$(wc -c < "$outfile")
    fi
    if ((outfile_size_after <= outfile_size_before)); then
        echo "Error: no benchmark results were written to $outfile" >&2
        exit 1
    fi
fi
