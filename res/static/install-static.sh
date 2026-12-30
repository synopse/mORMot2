#!/usr/bin/env bash
# Install the staged mORMot statics into ../../static (partial builds supported).
exec bash "$(dirname "$0")/compile-static.sh" install
