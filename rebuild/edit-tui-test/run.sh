#!/usr/bin/env bash
# 跑 rebuild/edit-tui-test 下所有 *.rkt，并做入口编译检查。
set -u
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/.." && pwd)"
raco make "$root/edit-tui/edit.rkt" "$root/edit-tui/app/plugins.rkt" || exit 1
raco make "$here"/*.rkt || exit 1
fail=0
while IFS= read -r f; do
  out="$(racket "$f" 2>&1)"
  code=$?
  if [ "$code" -ne 0 ] || printf '%s' "$out" | grep -Eqi '(^|[^a-z])(failure|error)([^a-z]|$)'; then
    printf 'FAIL: %s (exit %s)\n%s\n' "$f" "$code" "$out"
    fail=1
  fi
done < <(find "$here" -name '*.rkt' ! -name 'run.rkt' ! -path '*/compiled/*' | sort)
if [ "$fail" -eq 0 ]; then echo "rebuild/edit-tui-test: all clean"; else echo "rebuild/edit-tui-test: FAILURES above"; fi
exit "$fail"
