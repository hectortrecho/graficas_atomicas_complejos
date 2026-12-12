#!/usr/bin/env bash
set -euo pipefail

# Edit these for your system:
METAL="Fe"
OXSTATE="II"
COORD="6"
LIG_OCC="4 2"   # Must match the ligand list in ligantes, in the same order.

LIGAND_FILE="ligantes"
GEOMETRY_FILE="geometrias"
SPIN_FILE="spin"
OUTDIR="molsimplify_runs"

mkdir -p "$OUTDIR"

# Read non-empty lines, ignoring lines beginning with #
read_list() {
    local file="$1"
    grep -vE '^[[:space:]]*(#|$)' "$file"
}

while IFS= read -r ligand; do
    while IFS= read -r geometry; do
        while IFS= read -r spin; do
            # Make a filesystem-friendly run name.
            name="${METAL}_${ligand}_${geometry}_spin${spin}"
            name="${name//[^a-zA-Z0-9_.-]/_}"

            echo "Starting: $name"
            molsimplify legacy \
                -core "$METAL" \
                -oxstate "$OXSTATE" \
                -coord "$COORD" \
                -lig "$ligand" \
                -ligocc $LIG_OCC \
                -geometry "$geometry" \
                -spin "$spin" \
                -skipANN True \
                > "$OUTDIR/${name}.log" 2>&1
        done < <(read_list "$SPIN_FILE")
    done < <(read_list "$GEOMETRY_FILE")
done < <(read_list "$LIGAND_FILE")

echo "Finished. Logs are in: $OUTDIR/"

