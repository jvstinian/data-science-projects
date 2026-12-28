#!/usr/bin/env bash
set -euo pipefail

autopep8 -i -a -r --max-line-length 140 --exclude "*venv,.ipynb_checkpoints,*.ipynb" . 
black -l 140 .
