# SPDX-License-Identifier: GPL-3.0-or-later
# Regression checks for silent/misleading error paths in cmk.c and build.c:
#   - execute_process: COMMAND_ERROR_IS_FATAL NONE vs ANY/LAST/invalid, OUTPUT_FILE write failure,
#     and loud refusal of unsupported INPUT_FILE / ERROR_FILE.
#   - build.c: INCLUDE_DIRECTORIES genex failure stops compilation instead of silently dropping -I.
#   - build.c: multi-command N_CUSTOM failure stops the build without proceeding to dependent targets.
#   - build.c: XSPE_MEDIA_HOST allows non-FFmpeg values (default/lisp) and refuses ffmpeg / XSPE_WITH_FFMPEG=ON.
# Usage: sh tests/errors.sh ./xmbtools
set -eu
builder=$1
tmp=$(mktemp -d "${TMPDIR:-/tmp}/gui-check-errors.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

expect_fail() {
	label=$1
	pattern=$2
	shift 2
	if out=$("$@" 2>&1); then
		printf 'FAIL %s: expected failure, got exit 0:\n%s\n' "$label" "$out"
		exit 1
	fi
	case $out in
	*"$pattern"*) ;;
	*)
		printf 'FAIL %s: missing %s in:\n%s\n' "$label" "$pattern" "$out"
		exit 1
		;;
	esac
}

# 1. execute_process COMMAND_ERROR_IS_FATAL NONE vs ANY/LAST/invalid
cat > "$tmp/fatal_none.cmake" <<'EOF'
execute_process(COMMAND sh -c "exit 6" RESULT_VARIABLE rc COMMAND_ERROR_IS_FATAL NONE)
message("rc=${rc}")
EOF
out=$("$builder" -P "$tmp/fatal_none.cmake" 2>&1)
case $out in
*"rc=6"*) ;;
*) printf 'FAIL COMMAND_ERROR_IS_FATAL NONE:\n%s\n' "$out"; exit 1 ;;
esac

cat > "$tmp/fatal_any.cmake" <<'EOF'
execute_process(COMMAND sh -c "exit 4" COMMAND_ERROR_IS_FATAL ANY)
EOF
expect_fail "COMMAND_ERROR_IS_FATAL ANY" "the command failed (4)" "$builder" -P "$tmp/fatal_any.cmake"

cat > "$tmp/fatal_last.cmake" <<'EOF'
execute_process(COMMAND sh -c "exit 5" COMMAND_ERROR_IS_FATAL LAST)
EOF
expect_fail "COMMAND_ERROR_IS_FATAL LAST" "the command failed (5)" "$builder" -P "$tmp/fatal_last.cmake"

cat > "$tmp/fatal_bad.cmake" <<'EOF'
execute_process(COMMAND sh -c "true" COMMAND_ERROR_IS_FATAL BOGUS)
EOF
expect_fail "COMMAND_ERROR_IS_FATAL invalid" "COMMAND_ERROR_IS_FATAL" "$builder" -P "$tmp/fatal_bad.cmake"

# 2. execute_process OUTPUT_FILE write failure (writing to an existing directory fails with EISDIR)
mkdir -p "$tmp/adir"
cat > "$tmp/outf_err.cmake" <<EOF
execute_process(COMMAND sh -c "echo hi" OUTPUT_FILE "$tmp/adir")
EOF
expect_fail "OUTPUT_FILE write error" "OUTPUT_FILE" "$builder" -P "$tmp/outf_err.cmake"

# 3. execute_process unsupported INPUT_FILE / ERROR_FILE fail loudly
cat > "$tmp/input_file.cmake" <<EOF
execute_process(COMMAND sh -c "cat" INPUT_FILE "$tmp/fatal_none.cmake")
EOF
expect_fail "INPUT_FILE refused" "INPUT_FILE is not read here" "$builder" -P "$tmp/input_file.cmake"

cat > "$tmp/error_file.cmake" <<EOF
execute_process(COMMAND sh -c "true" ERROR_FILE "$tmp/err.txt")
EOF
expect_fail "ERROR_FILE refused" "ERROR_FILE is not read here" "$builder" -P "$tmp/error_file.cmake"

# 4. build.c: INCLUDE_DIRECTORIES genex error must fail the compile node instead of silently dropping -I
mkdir -p "$tmp/inc-src/src/sys/t1"
cat > "$tmp/inc-src/main.c" <<'EOF'
int main(void) { return 0; }
EOF
cat > "$tmp/inc-src/CMakeLists.txt" <<'EOF'
cmake_minimum_required(VERSION 3.28)
project(t C)
add_executable(kit main.c)
target_include_directories(kit PRIVATE $<TARGET_FILE:no_such_target>)
EOF
expect_fail "INCLUDE_DIRECTORIES genex" '$<TARGET_FILE:no_such_target>: no such target' \
	"$builder" --src "$tmp/inc-src" --build t1 --out "$tmp/inc-out"

# 5. build.c: multi-command N_CUSTOM succeeds when all commands succeed and fails when 2nd command fails
mkdir -p "$tmp/mc-src/src/sys/t1"
cat > "$tmp/mc-src/main.c" <<'EOF'
int main(void) { return 0; }
EOF
cat > "$tmp/mc-src/CMakeLists.txt" <<EOF
cmake_minimum_required(VERSION 3.28)
project(t C)
add_custom_target(step
    COMMAND sh -c "true"
    COMMAND sh -c "echo second-ok > '$tmp/mc-ok.txt'")
add_executable(kit main.c)
add_dependencies(kit step)
EOF
if ! out=$("$builder" --src "$tmp/mc-src" --build t1 --out "$tmp/mc-out" 2>&1); then
	printf 'FAIL multi-command custom success:\n%s\n' "$out"
	exit 1
fi
if [ ! -f "$tmp/mc-ok.txt" ] || [ "$(cat "$tmp/mc-ok.txt")" != "second-ok" ]; then
	printf 'FAIL multi-command custom did not run 2nd command\n'
	exit 1
fi

cat > "$tmp/mc-src/CMakeLists.txt" <<'EOF'
cmake_minimum_required(VERSION 3.28)
project(t C)
add_custom_target(step
    COMMAND sh -c "true"
    COMMAND /nonexistent/xspe-missing-cmd-for-test)
add_executable(kit main.c)
add_dependencies(kit step)
EOF
expect_fail "multi-command 2nd command fails" "error:" \
	"$builder" --src "$tmp/mc-src" --build t1 --out "$tmp/mc-out-fail"
if [ -e "$tmp/mc-out-fail/kit" ]; then
	printf 'FAIL multi-command failure still linked kit\n'
	exit 1
fi

# 6. build.c: XSPE_MEDIA_HOST allows non-FFmpeg values and refuses ffmpeg / XSPE_WITH_FFMPEG=ON
mkdir -p "$tmp/mh-src/src/sys/t1"
cat > "$tmp/mh-src/CMakeLists.txt" <<'EOF'
cmake_minimum_required(VERSION 3.28)
project(t C)
message("GOT_MEDIA_HOST=[${XSPE_MEDIA_HOST}]")
message("GOT_OLD_FFMPEG=[${XSPE_WITH_FFMPEG}]")
EOF
out=$("$builder" --src "$tmp/mh-src" --build t1 --configure-only --out "$tmp/mh-out1" 2>&1)
case $out in
*"GOT_MEDIA_HOST=[]"*) ;;
*) printf 'FAIL default should not force XSPE_MEDIA_HOST=none:\n%s\n' "$out"; exit 1 ;;
esac

out=$("$builder" --src "$tmp/mh-src" --build t1 --configure-only --out "$tmp/mh-out2" -D XSPE_MEDIA_HOST=lisp 2>&1)
case $out in
*"GOT_MEDIA_HOST=[lisp]"*) ;;
*) printf 'FAIL XSPE_MEDIA_HOST=lisp was not honoured:\n%s\n' "$out"; exit 1 ;;
esac

out=$("$builder" --src "$tmp/mh-src" --build t1 --configure-only --out "$tmp/mh-out3" -D XSPE_MEDIA_HOST=ffmpeg 2>&1)
case $out in
*"-D XSPE_MEDIA_HOST=ffmpeg not honoured:"*) ;;
*) printf 'FAIL XSPE_MEDIA_HOST=ffmpeg was not refused:\n%s\n' "$out"; exit 1 ;;
esac
case $out in
*"GOT_MEDIA_HOST=[]"*) ;;
*) printf 'FAIL XSPE_MEDIA_HOST=ffmpeg leaked into cache:\n%s\n' "$out"; exit 1 ;;
esac

out=$("$builder" --src "$tmp/mh-src" --build t1 --configure-only --out "$tmp/mh-out4" -D XSPE_WITH_FFMPEG=ON 2>&1)
case $out in
*"-D XSPE_WITH_FFMPEG=ON not honoured:"*) ;;
*) printf 'FAIL XSPE_WITH_FFMPEG=ON was not refused:\n%s\n' "$out"; exit 1 ;;
esac
case $out in
*"GOT_OLD_FFMPEG=[]"*) ;;
*) printf 'FAIL XSPE_WITH_FFMPEG=ON leaked into cache:\n%s\n' "$out"; exit 1 ;;
esac
