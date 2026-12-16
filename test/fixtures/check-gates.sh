#!/bin/sh
# Exercise the development gates in a throwaway repository.
set -eu
project=$(cd "$(dirname "$0")/../.." && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/herdr-gates.XXXXXXXX")
trap 'rm -rf "$scratch"' EXIT
trap 'exit 1' HUP INT TERM

fail() {
    cat "$scratch/output" >&2
    printf 'FAIL gate regression: %s\n' "$*" >&2
    exit 1
}

mkdir "$scratch/repo" "$scratch/bin"
cd "$scratch/repo"
git init -q
cp "$project/Makefile" .
cp -R "$project/tools" .
mkdir src test
git add Makefile tools

true_executable=/usr/bin/true
if [ ! -x "$true_executable" ]; then
    true_executable=/bin/true
fi
if make check EMACS="$true_executable" >"$scratch/output" 2>&1; then
    fail 'make accepted true as Emacs'
fi
grep -F 'FAIL Emacs:' "$scratch/output" >/dev/null || fail 'missing Emacs diagnostic'
mkdir file-tree
touch file-tree/alita-file-tree.el
for target in file-tree-integration real-tty; do
    if make "$target" ALITA_FILE_TREE_SRC="$PWD/file-tree" EMACS="$true_executable" >"$scratch/output" 2>&1; then
        fail "$target accepted true as Emacs"
    fi
    grep -F 'FAIL Emacs:' "$scratch/output" >/dev/null || fail "missing $target Emacs diagnostic"
done
if EMACS="$true_executable" tools/pre-commit >"$scratch/output" 2>&1; then
    fail 'pre-commit accepted true as Emacs'
fi
grep -F 'FAIL Emacs:' "$scratch/output" >/dev/null || fail 'missing hook Emacs diagnostic'

tools/install-hooks
hook=$(git rev-parse --git-path hooks)/pre-commit
cmp tools/pre-commit "$hook"
tools/install-hooks
printf '\n# Custom hook\n' >>"$hook"
cp "$hook" "$scratch/custom"
if tools/install-hooks >"$scratch/output" 2>&1; then
    fail 'installer accepted a customized hook'
fi
cmp "$scratch/custom" "$hook"

# Test exactly which files and contents reach the hook's staged snapshot.
printf 'staged\n' >staged
git add staged
printf 'unstaged\n' >staged
printf 'pending\n' >pending
git add -N pending
cp .git/index "$scratch/index"
cat >"$scratch/bin/make" <<'MAKE'
#!/bin/sh
set -eu
test "$#" -eq 1
test "$1" = check
test "$(cat staged)" = staged
test ! -e pending
printf 'PASS snapshot contents\n'
exit "${GATE_TEST_EXIT:-0}"
MAKE
chmod +x "$scratch/bin/make"
PATH="$scratch/bin:$PATH" tools/pre-commit >"$scratch/output" 2>&1
grep -F 'PASS snapshot contents' "$scratch/output" >/dev/null || fail 'snapshot check did not run'
cmp "$scratch/index" .git/index
if GATE_TEST_EXIT=17 PATH="$scratch/bin:$PATH" tools/pre-commit >"$scratch/output" 2>&1; then
    fail 'pre-commit ignored a failing check'
fi
grep -F 'PASS snapshot contents' "$scratch/output" >/dev/null || fail 'failure occurred before the check'
cmp "$scratch/index" .git/index
printf 'PASS gate regressions\n'
