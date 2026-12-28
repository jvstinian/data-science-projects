#!/usr/bin/env bash
set -euo pipefail

echo "Running 'python linter'"

flake8 --max-line-length=140 --exclude "*venv,.ipynb_checkpoints"
autopep8 -d -a -r --max-line-length 140 --exit-code --exclude "*venv,.ipynb_checkpoints,*.ipynb" .
# I believe black already excludes venv
black -l 140 --check .
