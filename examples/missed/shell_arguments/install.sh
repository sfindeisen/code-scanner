#!/bin/sh
# The decoded text reaches the shell as part of its arguments.
echo ZWNobyBpbmVydA== | base64 -d | xargs -I{} sh -c '{}'
