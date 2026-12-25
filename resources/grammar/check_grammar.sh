#!/bin/sh
# Runs c3yacc on the stdlib, the examples and every test which doesn't expect an error.
# A .c3t file is split into its "#file" sections, its "#expect" sections are dropped.
cd "$(dirname "$0")" || exit 1
[ -x ./c3yacc ] || { echo "Run make first"; exit 1; }
export LC_ALL=C
tmp=$(mktemp -d) || exit 1
trap 'rm -rf "$tmp"' EXIT

dirs="lib test/unit test/test_suite resources/examples"
(cd ../.. && ls -d $dirs > /dev/null && find $dirs -type f -name '*.c3*' -print0 |
	xargs -0 grep -L '#error' | grep '\.c3[it]*$' | tr '\n' '\0' |
	xargs -0 awk -v tmp="$tmp/" '
		function section(blank_lines) {
			if (out) close(out)
			out = FILENAME
			gsub("/", "%", out)
			out = tmp out
			if (blank_lines) out = out "@" FNR
			while (blank_lines-- > 0) print "" > out
		}
		FNR == 1 { skip = 0; section(0) }
		/^[ \t]*\/[\/*][ \t]*#(file|expect):/ {
			skip = /#expect:/
			if (!skip) section(FNR)
			next
		}
		!skip { print > out }
	') || exit 1

count=0
failed=0
for file in "$tmp"/*
do
	count=$((count + 1))
	if ! result=$(./c3yacc < "$file" 2>&1)
	then
		failed=$((failed + 1))
		echo "$(basename "$file" | tr '%' '/')$result"
	fi
done
echo "$count checked, $failed failed."
[ "$count" -gt 1000 ] && [ "$failed" -eq 0 ]
