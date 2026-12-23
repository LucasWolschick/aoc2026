#!/bin/bash

INPUT_FILE="${INPUT_FILE:-input.txt}"

script_path=$(dirname "$0")

if [ -z "$1" ]; then
    echo "usage: run dayXX"
    exit 1
fi

runhaskell "${script_path}/${1}/solution.hs" <"${script_path}/${1}/${INPUT_FILE}"
