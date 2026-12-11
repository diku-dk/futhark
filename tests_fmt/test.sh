#!/bin/sh
test_dir="TEMP"
diff_error=0

rm -rf "$test_dir" && mkdir "$test_dir"
for file in *.fut; do
    fmtFile=$test_dir/$(basename -s .fut $file).fmt.fut
    if futhark fmt --check expected/$file; then
        futhark fmt < $file > $fmtFile
        if ! cmp --silent expected/$file $fmtFile; then
            echo "$file didn't format as expected"
            diff_error=1
        else
            rm $fmtFile
        fi
    fi
done

if futhark fmt --check < if.fut > /dev/null 2>&1; then
    echo "--check accepted unformatted standard input"
    diff_error=1
fi

if [ "$(futhark fmt --check if.fut lambda.fut 2>&1 | grep -c 'not formatted')" != 2 ]; then
    echo "--check did not report every unformatted file"
    diff_error=1
fi

exit $diff_error
