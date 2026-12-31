#!/bin/bash
# Tell whether there is a newer release than the one that is installed.
set -euo pipefail

installed=$(cat VERSION)
latest=$(curl -fsS https://releases.example.com/tool/latest.json |
    python3 -c 'import json, sys; print(json.load(sys.stdin)["version"])')

if [[ $installed == "$latest" ]]; then
    echo "up to date"
else
    echo "version $latest is available"
fi
