#!/bin/sh
# Run the D-Bus integration test in a private session bus.
# Usage: tests/dbus-integration.sh [-L DIR]...   (extra load paths, e.g. compat)
cd "$(dirname "$0")/.." || exit 1
exec dbus-run-session -- sh -c '
  emacs -Q --batch "$@" -L . -l tests/dbus-backend.el >tests/dbus-backend.log 2>&1 &
  emacs_pid=$!
  python3 tests/dbus_integration.py
  status=$?
  kill $emacs_pid 2>/dev/null
  exit $status
' sh "$@"
