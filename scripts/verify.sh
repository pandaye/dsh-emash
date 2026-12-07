#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

FILES=(
  dsh-emash-dsh.el
  dsh-emash-ui.el
  dsh-emash-markdown.el
  dsh-emash-render.el
  dsh-emash-input.el
  dsh-emash-session.el
  dsh-emash.el
)

echo "==> 1. Byte-compile production modules (free-variable warnings fail)"
COMPILE_OUT=$(emacs -Q --batch -L "$ROOT" \
  --eval '(setq byte-compile-error-on-warn nil)' \
  -f batch-byte-compile "${FILES[@]}" 2>&1) || {
    echo "$COMPILE_OUT"
    rm -f "$ROOT"/*.elc
    exit 1
  }
echo "$COMPILE_OUT"
rm -f "$ROOT"/*.elc
if echo "$COMPILE_OUT" | grep -q "reference to free variable"; then
  echo "FAIL: reference to free variable detected"
  exit 1
fi

echo "==> 2. Clean load check (must be silent)"
LOAD_OUT=$(emacs -Q --batch -L "$ROOT" -l dsh-emash.el 2>&1)
if [ -n "$LOAD_OUT" ]; then
  echo "FAIL: clean load printed output:"
  echo "$LOAD_OUT"
  exit 1
fi

echo "==> 3. Run offline ERT unit tests"
emacs -Q --batch -L "$ROOT" -L "$ROOT/test" \
  -l test/dsh-emash-test.el \
  -f ert-run-tests-batch-and-exit

echo "==> ALL CHECKS PASSED"
