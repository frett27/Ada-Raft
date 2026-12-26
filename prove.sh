#!/usr/bin/env bash
# Prove the SPARK core of the library (no network code).
# Exits non-zero when any check is left unproved.
set -euo pipefail
cd "$(dirname "$0")"
exec alr --non-interactive exec -- gnatprove -P raft.gpr --mode=all \
   -u message_buffer.adb raft-rules.adb raft-log_proof.ads raft-sessions.adb \
   raft-snapshot_transfer.adb \
   --level=2 --timeout=20 --report=fail --checks-as-errors=on -j0 "$@"
