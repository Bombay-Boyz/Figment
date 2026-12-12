#!/usr/bin/env bash
# Is the repository fit to release? Run from the repository root.
#
#   scripts/check-release.sh            everything (several minutes)
#   scripts/check-release.sh --quick    only the checks that need no build
#   scripts/check-release.sh --strict   warnings (an undated changelog entry,
#                                       a stale tag) fail the run too
#   HC=ghc-9.12.4 scripts/check-release.sh   build with a particular compiler
#
# What it checks, for figment, figment-wai and figment-dhall:
#   * no scratch files (patches, apply scripts) are tracked by git
#   * the cabal version has a changelog entry, and the entry has a date
#   * the README, which Hackage renders, has no relative links (they work on
#     GitHub and 404 on Hackage)
#   * `cabal check`
#   * the source tarball (`cabal sdist`) holds what the tests and the
#     documentation read from disk, and no scratch files
#   * the three tarballs, unpacked together, build and pass their tests
#     with warnings as errors, which is what a downstream packager does
#   * Haddock builds for Hackage
# It never tags, uploads or pushes anything. Release order: figment first
# (the other two require it), then figment-wai and figment-dhall.
set -uo pipefail

QUICK=0
STRICT=0
for arg in "$@"; do
  case "$arg" in
    --quick) QUICK=1 ;;
    --strict) STRICT=1 ;;
    -h | --help) sed -n '2,24p' "$0"; exit 0 ;;
    *) echo "unknown option: $arg" >&2; exit 2 ;;
  esac
done

cd "$(dirname "$0")/.."
ROOT=$PWD
PROJECT=cabal.ecosystem.project
PACKAGES="figment:. figment-wai:figment-wai figment-dhall:figment-dhall"
HCFLAG=()
[ -n "${HC:-}" ] && HCFLAG=(-w "$HC")

failures=0
warnings=0
fail() { echo "  FAIL: $*"; failures=$((failures + 1)); }
warn() { echo "  warn: $*"; warnings=$((warnings + 1)); }
ok() { echo "  ok:   $*"; }
section() { echo; echo "== $*"; }

cabal_field() { # cabal_field FILE FIELD
  awk -v f="$2:" 'tolower($1) == tolower(f) { print $2; exit }' "$1"
}

# --- scratch files -----------------------------------------------------------
section "scratch files"
stray=$(git ls-files | grep -E '(^|/)(apply|fix|finish)[-a-z]*\.py$|\.patch$|\.orig$|\.rej$' || true)
if [ -n "$stray" ]; then
  fail "tracked scratch files (remove with git rm):"
  echo "$stray" | sed 's/^/        /'
else
  ok "no patches or apply scripts are tracked"
fi
if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  warn "the working tree has uncommitted changes to tracked files"
fi

# --- versions, changelogs, tags --------------------------------------------------
section "versions, changelogs, tags"
for entry in $PACKAGES; do
  name=${entry%%:*}
  dir=${entry#*:}
  version=$(cabal_field "$dir/$name.cabal" version)
  if [ -z "$version" ]; then
    fail "$name: no version in $dir/$name.cabal"
    continue
  fi
  heading=$(grep -E "^## ${version//./\\.}( |$)" "$dir/CHANGELOG.md" | head -1 || true)
  if [ -z "$heading" ]; then
    fail "$name $version: $dir/CHANGELOG.md has no '## $version' entry"
  elif ! echo "$heading" | grep -qE ' — [0-9]{4}-[0-9]{2}-[0-9]{2}$'; then
    warn "$name $version: the changelog entry has no date; write '## $version — YYYY-MM-DD' when you release"
  else
    ok "$name $version has a dated changelog entry"
  fi
  if [ "$name" = figment ]; then tag="v$version"; else tag="$name-v$version"; fi
  if git rev-parse -q --verify "refs/tags/$tag" > /dev/null; then
    if [ "$(git rev-parse "$tag^{commit}")" = "$(git rev-parse HEAD)" ]; then
      ok "tag $tag is on HEAD"
    else
      warn "tag $tag exists but is not on HEAD: delete and recreate it on the release commit (git tag -d $tag; git push origin :refs/tags/$tag)"
    fi
  else
    ok "tag $tag does not exist yet (create it after the upload)"
  fi
done

# --- Hackage-facing text ------------------------------------------------------------
section "README links"
for entry in $PACKAGES; do
  name=${entry%%:*}
  dir=${entry#*:}
  rel=$(grep -nP '\]\((?!https?://|mailto:|#)[^)]*\)|^\[[^]]*\]:\s+(?!https?://|#)\S' "$dir/README.md" || true)
  if [ -n "$rel" ]; then
    fail "$dir/README.md has relative links, which 404 on Hackage; use https://github.com/Bombay-Boyz/Figment/blob/main/... :"
    echo "$rel" | sed 's/^/        /'
  else
    ok "$dir/README.md: all links are absolute"
  fi
done

if [ "$QUICK" = 1 ]; then
  section "skipped (--quick): cabal check, sdist, build and test from the tarballs, haddock"
else
  # --- cabal check ------------------------------------------------------------------
  section "cabal check"
  for entry in $PACKAGES; do
    name=${entry%%:*}
    dir=${entry#*:}
    if out=$(cd "$dir" && cabal check 2>&1); then
      ok "$name"
    else
      fail "$name: cabal check"
      echo "$out" | sed 's/^/        /'
    fi
  done

  # --- source tarballs -------------------------------------------------------------------
  section "source tarballs"
  work=$(mktemp -d)
  trap 'rm -rf "$work"' EXIT
  mkdir "$work/sdist" "$work/unpacked"
  if ! cabal sdist all --project-file="$PROJECT" --output-directory "$work/sdist" > "$work/sdist.log" 2>&1; then
    fail "cabal sdist"
    sed 's/^/        /' "$work/sdist.log"
  else
    # `all` also packages the examples, which are never released
    rm -f "$work"/sdist/figment-warp-example-*.tar.gz "$work"/sdist/figment-servant-example-*.tar.gz
    need() { # need TARBALL PATH...
      local tarball=$1
      shift
      local listing
      listing=$(tar -tzf "$tarball")
      for p in "$@"; do
        echo "$listing" | grep -qE "^[^/]+/$p\$" || fail "$(basename "$tarball") lacks $p"
      done
    }
    for t in "$work"/sdist/*.tar.gz; do
      tar -xzf "$t" -C "$work/unpacked"
      case "$(basename "$t")" in
        figment-[0-9]*)
          need "$t" README.md CHANGELOG.md LICENSE figment.cabal docs/tutorial.md docs/cookbook.md \
            docs/troubleshooting.md docs/examples/errors.txt docs/examples/sources.txt \
            docs/examples/service.toml test/Docs/Service.hs test/Spec.hs ;;
        figment-wai-*) need "$t" README.md CHANGELOG.md LICENSE src/Figment/Wai.hs test/Spec.hs ;;
        figment-dhall-*) need "$t" README.md CHANGELOG.md LICENSE src/Figment/Dhall.hs test/Spec.hs ;;
      esac
      if tar -tzf "$t" | grep -qE '(^|/)(apply|fix|finish)[-a-z]*\.py$|\.patch$'; then
        fail "$(basename "$t") contains scratch files"
      fi
      ok "$(basename "$t")"
    done

    # --- build and test what a packager receives ---------------------------------------------
    section "build and test from the tarballs (warnings are errors)"
    cd "$work/unpacked" || exit 1
    {
      echo "packages:"
      for d in */; do echo "  ${d%/}"; done
      grep -E '^index-state:' "$ROOT/$PROJECT"
      echo "tests: True"
    } > cabal.project
    if cabal build all --flags=dev "${HCFLAG[@]}" > "$work/build.log" 2>&1; then
      ok "build"
    else
      fail "build from the tarballs"
      tail -40 "$work/build.log" | sed 's/^/        /'
    fi
    if cabal test all --flags=dev "${HCFLAG[@]}" --test-show-details=failures > "$work/test.log" 2>&1; then
      ok "tests"
    else
      fail "tests from the tarballs"
      tail -60 "$work/test.log" | sed 's/^/        /'
    fi

    section "haddock for Hackage"
    if cabal haddock all --haddock-for-hackage --enable-documentation "${HCFLAG[@]}" > "$work/haddock.log" 2>&1; then
      ok "haddock"
      grep -E 'Warning|could not find link' "$work/haddock.log" | sort -u | head -20 | sed 's/^/        /'
    else
      fail "haddock"
      tail -40 "$work/haddock.log" | sed 's/^/        /'
    fi
    cd "$ROOT" || exit 1
  fi
fi

section "result"
echo "  $failures failure(s), $warnings warning(s)"
if [ "$failures" -gt 0 ] || { [ "$STRICT" = 1 ] && [ "$warnings" -gt 0 ]; }; then
  echo "  NOT ready to release"
  exit 1
fi
echo "  ready, apart from any warnings above"
