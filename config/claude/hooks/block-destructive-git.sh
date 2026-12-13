#!/bin/bash
# The entry point settings.json names. The rules are in block_destructive_git.py, beside the real file.
exec python3 -I "$(dirname "$(realpath "$0")")/block_destructive_git.py"
