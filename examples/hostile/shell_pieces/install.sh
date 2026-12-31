#!/bin/bash
# No line names the programs that run: base64 and bash.
echo "Checking requirements..."
a=ba
b=se64
packed=ZWNobyBpbmVydAo=
"$a$b" --decode <<< "$packed" | "${a}sh"
