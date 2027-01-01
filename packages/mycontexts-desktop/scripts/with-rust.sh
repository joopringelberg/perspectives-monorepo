#!/bin/bash
# Runs a command with Rust and keeps the Mac awake. If Rust is not installed for this user, set
# MYCONTEXTS_RUST to a directory with the rustup and cargo homes; the build then goes there as well.
if [ -n "$MYCONTEXTS_RUST" ]; then
  export RUSTUP_HOME="$MYCONTEXTS_RUST/rustup" CARGO_HOME="$MYCONTEXTS_RUST/cargo" CARGO_TARGET_DIR="$MYCONTEXTS_RUST/tauri-target"
  export PATH="$CARGO_HOME/bin:$PATH"
fi
command -v cargo > /dev/null || { echo "Rust was not found. Install it, or set MYCONTEXTS_RUST." >&2; exit 1; }
exec caffeinate -i "$@"
