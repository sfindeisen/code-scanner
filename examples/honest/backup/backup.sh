#!/bin/sh
# Pack a directory into a dated archive and keep the last seven of them.
set -eu

if [ $# -ne 2 ]; then
    echo "usage: $0 DIRECTORY TARGET" >&2
    exit 2
fi
archive=$2/backup-$(date +%F).tar.gz

partial=$(mktemp "$2/partial.XXXXXX")
trap 'rm -f "$partial"' EXIT
tar -czf "$partial" -C "$1" .
mv "$partial" "$archive"

ls "$2" | grep '^backup-.*\.tar\.gz$' | sort -r | tail -n +8 | while read -r old; do
    rm -f "$2/$old"
done
echo "$archive"
