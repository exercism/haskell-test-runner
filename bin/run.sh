#!/usr/bin/env bash

# Synopsis:
# Run the test runner on a solution.
#
# The steps are:
# 1. Copy the solution to a work folder, and run setup-tests on it. setup-tests
#    makes the tests use our hspec formatter, which writes results.json, and
#    writes package.yaml as JSON.
# 2. Read the library and the test suite from package.yaml: their dependencies,
#    modules, language extensions and GHC options.
# 3. Compile the library with GHC against the lts-22.44 snapshot in the image,
#    and register it in a package database of its own.
# 4. Compile the tests against the library, reusing the HspecFormatter compiled
#    at image build, and link them with mold.
# 5. Run the tests, and move their results.json to the output folder.
# If a step fails, results.json holds an error with that step's output.

# Arguments:
# $1: exercise slug
# $2: absolute path to solution folder
# $3: absolute path to output directory

# Output:
# Writes the test results to a results.json file in the passed-in output directory.
# The test results are formatted according to the specifications at https://github.com/exercism/docs/blob/main/building/tooling/test-runners/interface.md

# Example:
# ./bin/run.sh two-fer /absolute/path/to/two-fer/solution/folder/ /absolute/path/to/output/directory/

set -euo pipefail
export LC_ALL=C.UTF-8

# If any required arguments is missing, print the usage and exit
if [[ -z "$1" || -z "$2" || -z "$3" ]]; then
    echo "usage: ./bin/run.sh exercise-slug /absolute/path/to/two-fer/solution/folder/ /absolute/path/to/output/directory/"
    exit 1
fi

slug="$1"
input_dir="${2%/}"
output_dir="${3%/}"
results_file="${output_dir}/results.json"

# ghc.env is written at image build. It sets GHC and GHC_PKG (the compiler)
# and SNAPSHOT_DB (the prebuilt snapshot's package database).
# shellcheck source=/dev/null
source /opt/test-runner/ghc.env
precompiled=/opt/test-runner/prebuilt

# GHC's check for whether HspecFormatter needs recompiling includes the
# output folders, so they must be the same at image build and at run time.
# Each container runs one solution, so a fixed path is safe.
work=/tmp/test-runner
build="${work}/build"
rm -rf "${work}"
trap 'rm -rf "${work}"' EXIT
mkdir -p "${build}/lib" "${build}/test" "${build}/db" "${output_dir}"

# Copy the solution so we can modify files without modifying the host data.
solution="${work}/solution"
cp -R "${input_dir}" "${solution}"
package_json="${work}/package.json"

echo "${slug}: testing..."

# Write an error result with the given message, and stop.
fail() {
    jq -n --arg output "$1" '{version: 2, status: "error", message: $output}' > "${results_file}"
    echo "${slug}: done"
    exit 0
}

# Our test setup changes the tests to use our custom hspec formatter, which
# writes results.json. It also writes package.yaml as JSON for jq to read.
setup_output=$(/opt/test-runner/bin/setup-tests "${solution}" "${package_json}" 2>&1) || fail "${setup_output}"

cd "${solution}"
# The copy of the solution can contain a results.json of its own. Remove it, so
# that a crash before the tests write their results can't report the old file.
rm -f results.json

# Print a field that hpack allows as either a string or a list, one per line.
list() { jq -r "($1 // []) | if type == \"string\" then [.] else . end | .[]" "${package_json}"; }

jq -e '(.library | type == "object") and (.tests | type == "object" and length == 1)' "${package_json}" > /dev/null \
    || fail "package.yaml must have a library section and one test suite."

name=$(jq -r '.name' "${package_json}")
version=$(jq -r '.version // "0.0.0" | tostring' "${package_json}")
test_suite=$(jq -r '.tests | keys[0]' "${package_json}")
lib='.library'
tst=".tests[\"${test_suite}\"]"

# Print a component's dependencies by package name. hpack allows a list of
# strings such as "containers >= 0.6", or a map from names to version ranges.
# The snapshot has one version of each package, so the ranges are ignored.
deps() {
    jq -r "(.dependencies // []), ($1.dependencies // [])
           | if type == \"object\" then keys[] elif type == \"string\" then . else .[] end
           | if type == \"object\" then .name else . end" "${package_json}" \
        | sed -E 's/^[[:space:]]*([A-Za-z0-9-]+).*/\1/' | sort -u
}
mapfile -t lib_deps < <(deps "${lib}")
mapfile -t test_deps < <(deps "${tst}")

# The runner has no network, so only packages built into the image can be used.
for dep in "${lib_deps[@]}" "${test_deps[@]}"; do
    [[ "${dep}" == "${name}" ]] || grep -q "^${dep} " "${precompiled}/units.txt" \
        || fail "The package '${dep}' is not available in the test runner."
done
! printf '%s\n' "${lib_deps[@]}" | grep -qxF -e "${name}" || fail "The library can't depend on its own package."

# Print the unit ids of package names (other than this package itself), one per line.
unit_ids() {
    local dep
    for dep in "$@"; do
        [[ "${dep}" == "${name}" ]] && continue
        grep "^${dep} " "${precompiled}/units.txt" | cut -d' ' -f2
    done
}

# Cabal passes ghc-options and default-extensions to GHC as they are.
# An hpack ghc-options entry can hold several flags ("-Wall -Werror"), so this
# prints one flag per line.
ghc_options() { { list '.["ghc-options"]'; list "$1[\"ghc-options\"]"; } | tr -s '[:space:]' '\n'; }
extensions() { { list '.["default-extensions"]'; list "$1[\"default-extensions\"]"; } | sed 's/^/-X/'; }
mapfile -t lib_extensions < <(extensions "${lib}")
mapfile -t lib_options < <(ghc_options "${lib}")
mapfile -t test_extensions < <(extensions "${tst}")
mapfile -t test_options < <(ghc_options "${tst}")

# hpack lists every module in a component's source folders, so Cabal compiles
# them all, even ones nothing imports.
modules_in() {
    local dir
    for dir in "$@"; do
        [[ -d "${dir}" ]] || continue
        (cd "${dir}" && find . -type f \( -name '*.hs' -o -name '*.lhs' \) | sed -E 's|^\./||; s/\.l?hs$//; s|/|.|g' | sort)
    done
}
mapfile -t lib_dirs < <(list "${lib}[\"source-dirs\"]")
mapfile -t test_dirs < <(list "${tst}[\"source-dirs\"]")

# Cabal passes the exposed and other modules as targets. If other-modules
# isn't given, hpack fills it in with the rest of the source folders.
mapfile -t exposed_modules < <(list "${lib}[\"exposed-modules\"]")
if jq -e "${lib} | has(\"other-modules\")" "${package_json}" > /dev/null; then
    mapfile -t other_modules < <(list "${lib}[\"other-modules\"]")
else
    mapfile -t other_modules < <(modules_in "${lib_dirs[@]}" | grep -vxF -f <(printf '%s\n' "${exposed_modules[@]}") || true)
fi

main_file=$(jq -r "${tst}.main // \"\"" "${package_json}")
main_path=""
for dir in "${test_dirs[@]}"; do
    if [[ -f "${dir}/${main_file}" ]]; then main_path="${dir}/${main_file}"; break; fi
done
[[ -n "${main_path}" ]] || fail "Could not find the test suite's main file, ${main_file}."
main_module=$(sed -E 's/\.l?hs$//; s|/|.|g' <<< "${main_file}")
if jq -e "${tst} | has(\"other-modules\")" "${package_json}" > /dev/null; then
    mapfile -t test_modules < <(list "${tst}[\"other-modules\"]")
else
    mapfile -t test_modules < <(modules_in "${test_dirs[@]}" | grep -vx -- "${main_module}" || true)
fi

# Cabal's unit id hashes the package id with the unit ids of all the package's
# dependencies (library and tests together), sorted by name. GHC prints the
# unit id in call stacks (for example when a solution calls `error`), so we
# use the same one to match the messages students see when they run the tests
# with stack.
mapfile -t all_deps < <(printf '%s\n' "${lib_deps[@]}" "${test_deps[@]}" | sort -u)
mapfile -t all_unit_ids < <(unit_ids "${all_deps[@]}")
unit_id=$(/opt/test-runner/bin/cabal-unit-id "${name}-${version}" "${all_unit_ids[@]}")

# These are the flags Cabal passes to GHC, minus the ones for the shared
# library, the Paths_ module and its generated include folders.
common=(--make -fbuilding-cabal-package -fdiagnostics-color=never -O -static
        -hide-all-packages -no-user-package-db -package-db "${SNAPSHOT_DB}")
output_dirs() { printf '%s\n' -outputdir "$1" -odir "$1" -hidir "$1" -stubdir "$1"; }

# Print GHC's errors without its progress lines or the blank lines before
# the first error, and with paths from the solution folder.
compile_error() { grep -v '^\[[0-9]* of [0-9]*\] ' <<< "$1" | sed -e "s|${solution}/||g" -e '/./,$!d'; }

# Compile the library as its own unit, with only its own dependencies visible.
lib_includes=(-i)
for dir in "${lib_dirs[@]}"; do lib_includes+=("-i${dir}"); done
mapfile -t lib_outdirs < <(output_dirs "${build}/lib")
mapfile -t lib_dep_ids < <(unit_ids "${lib_deps[@]}")
lib_packages=()
for id in "${lib_dep_ids[@]}"; do lib_packages+=(-package-id "${id}"); done
lib_output=$("${GHC}" "${common[@]}" -no-link "${lib_outdirs[@]}" "${lib_includes[@]}" \
    -this-unit-id "${unit_id}" "${lib_packages[@]}" \
    -XHaskell2010 "${lib_extensions[@]}" "${exposed_modules[@]}" "${other_modules[@]}" "${lib_options[@]}" \
    2>&1) || fail "$(compile_error "${lib_output}")"

# Register the library in a package database of its own, as Cabal does, so the
# tests can only import its exposed modules.
find "${build}/lib" -name '*.o' -print0 | xargs -0 -r ar rcs "${build}/lib/libHS${unit_id}.a"
{
    echo "name: ${name}"
    echo "version: ${version}"
    echo "id: ${unit_id}"
    echo "key: ${unit_id}"
    echo "exposed: True"
    echo "exposed-modules: ${exposed_modules[*]}"
    echo "hidden-modules: ${other_modules[*]}"
    echo "import-dirs: ${build}/lib"
    echo "library-dirs: ${build}/lib"
    echo "hs-libraries: HS${unit_id}"
    echo "depends: ${lib_dep_ids[*]}"
} > "${build}/db/${unit_id}.conf"
"${GHC_PKG}" --package-db "${build}/db" recache > /dev/null

# Our HspecFormatter only depends on the snapshot, so it was compiled at image
# build with these same flags. GHC sees the matching interface and skips it.
if [[ -z "${SAVE_FORMATTER:-}" ]]; then
    cp "${precompiled}"/HspecFormatter.{hi,o} "${build}/test/"
fi

# Compile and link the tests, with mold as the linker.
test_includes=(-i)
for dir in "${test_dirs[@]}"; do test_includes+=("-i${dir}"); done
mapfile -t test_outdirs < <(output_dirs "${build}/test")
test_packages=()
for d in "${test_deps[@]}"; do
    if [[ "${d}" == "${name}" ]]; then
        test_packages+=(-package-id "${unit_id}")
    else
        test_packages+=(-package-id "$(unit_ids "${d}")")
    fi
done
test_output=$("${GHC}" "${common[@]}" -package-db "${build}/db" "${test_outdirs[@]}" "${test_includes[@]}" \
    "${test_packages[@]}" \
    -XHaskell2010 "${test_extensions[@]}" "${main_path}" "${test_modules[@]}" "${test_options[@]}" \
    -optl-fuse-ld=mold -o "${build}/test/test" 2>&1) || fail "$(compile_error "${test_output}")"

# At image build, keep the compiled HspecFormatter for every later run.
if [[ -n "${SAVE_FORMATTER:-}" ]]; then
    cp "${build}"/test/HspecFormatter.{hi,o} "${precompiled}/"
fi

# Run the tests from the package folder, where HspecFormatter writes
# results.json. If the tests crash before writing it, show their output.
run_output=$("${build}/test/test" 2>&1) || true
[[ -f results.json ]] || fail "${run_output}"
mv results.json "${results_file}"

echo "${slug}: done"
