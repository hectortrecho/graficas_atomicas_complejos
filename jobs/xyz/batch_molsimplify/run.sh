# Read two whitespace-separated fields per line: geometry and coordination number.
# Blank lines and full-line comments are ignored.
mapfile -t geometry_rows < <(
    sed -e 's/[[:space:]]*#.*$//' \
        -e 's/^[[:space:]]*//' \
        -e 's/[[:space:]]*$//' \
        "$SCRIPT_DIR/$GEOMETRY_FILE" |
    awk 'NF { if (NF != 2) { print "Invalid geometry row: " $0 > "/dev/stderr"; exit 1 } print $1, $2 }'
)

# Ensure the files contain usable entries.
((${#ligands[@]}))      || { echo "ERROR: No ligands found." >&2; exit 1; }
((${#geometry_rows[@]})) || { echo "ERROR: No geometry/coordination pairs found." >&2; exit 1; }
((${#spins[@]}))        || { echo "ERROR: No spin values found." >&2; exit 1; }

successes=0
failures=0

for ligand in "${ligands[@]}"; do
    for row in "${geometry_rows[@]}"; do
        read -r geometry coord <<< "$row"

        # This ligand is monodentate and repeated to fill every coordination site.
        lig_occ="$coord"

        for spin in "${spins[@]}"; do
            safe_ligand="${ligand//[^a-zA-Z0-9_.-]/_}"
            safe_geometry="${geometry//[^a-zA-Z0-9_.-]/_}"
            safe_spin="${spin//[^a-zA-Z0-9_.-]/_}"
            run_name="${METAL}_${safe_ligand}_${safe_geometry}_coord${coord}_spin${safe_spin}"
            run_dir="$OUTDIR/$run_name"

            if [[ -e "$run_dir" ]]; then
                echo "Skipping existing run: $run_name"
                continue
            fi
            mkdir -p "$run_dir"

            echo "Starting: $run_name"
            if (
                cd "$run_dir"
                molsimplify legacy \
                    -core "$METAL" \
                    -oxstate "$OXSTATE" \
                    -coord "$coord" \
                    -lig "$ligand" \
                    -ligocc "$lig_occ" \
                    -geometry "$geometry" \
                    -spin "$spin" \
                    -skipANN True
            ) > "$run_dir/run.log" 2>&1; then
                touch "$run_dir/OK"
                ((successes += 1))
            else
                status=$?
                echo "FAILED (exit $status): $run_name — see $run_dir/run.log" >&2
                touch "$run_dir/FAILED"
                ((failures += 1))
            fi
        done
    done
done

echo "Finished: $successes succeeded, $failures failed."
echo "Run folders and logs: $OUTDIR"
