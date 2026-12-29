#!/bin/sh

set -eu

# Update the list of extensions once we have files with them.
for f in *.fut_soacs; do
    echo "# $f"
    futhark dev "$f" > "$f.actual" 2>&1 || true
    diff -u "$f.expected" "$f.actual"
done
