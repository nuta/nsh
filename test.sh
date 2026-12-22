#!/bin/bash
set -eu

if [[ ! -n "${SKIP_BUILD:-}" ]]; then
  cargo build
fi

cargo test
bun test --concurrent tests "$@"
