#!/bin/bash
# Loads changed config files into each running Emacs server which runs this config: the code
# editor's default server, and Org.app's emacs-yak (see init.el). See scripts/reload.el for what it
# does with each kind of file.
#
# Usage: reload.sh [FILE...]
#
# Without FILEs, it reloads the files changed by the last commit. RESET may name variables, separated
# by spaces, to set to their defvars' values; reload.el warns about defvars which may need this.
# SERVERS overrides the servers, e.g. SERVERS=scratch for a throwaway daemon.

set -u
repo_dir=$(cd "$(dirname "$0")/.." && pwd)
cd "$repo_dir" || exit 1

if [ $# -eq 0 ]; then
  set -- $(git diff-tree --no-commit-id --name-only -r HEAD)
fi

files=""
for f in "$@"; do
  case $f in
    /*) ;;
    *) f=$repo_dir/$f ;;
  esac
  files="$files \"$f\""
done
report=$(mktemp)
trap 'rm -f "$report"' EXIT
form="(progn (load \"$repo_dir/scripts/reload.el\" nil t)
  (with-temp-file \"$report\" (insert (reload-config/files (list $files) '(${RESET:-}))))
  t)"

status=0
for server in ${SERVERS:-server emacs-yak}; do
  if ! emacsclient -s "$server" -e t >/dev/null 2>&1; then
    echo "$server: not running"
    continue
  fi
  if error=$(emacsclient -s "$server" -e "$form" 2>&1 >/dev/null) && [ -z "$error" ]; then
    sed "s/^/$server: /" "$report"
    echo
  else
    echo "$server: $error"
    status=1
  fi
done
exit $status
