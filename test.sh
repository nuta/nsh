#!/bin/bash
set -eu

if [[ ! -n "${SKIP_BUILD:-}" ]]; then
  cargo build --workspace
fi

cargo test --workspace
bun test --concurrent tests "$@"
