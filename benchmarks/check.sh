#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$script_dir"

output_dir="${TMPDIR:-/tmp}/elm-physics-benchmark-check"
mkdir -p "$output_dir"

for source in src/*.elm
do
    module="${source##*/}"
    module="${module%.elm}"
    elm make "$source" --output="$output_dir/$module.html"
done

for source in profiling/*.js
do
    node --check "$source"
done

(
    cd profiling
    elm make src/ProfileRestingBoxes.elm --optimize --output="$output_dir/profile.js"
    node runner.js "$output_dir/profile.js" 0
)
