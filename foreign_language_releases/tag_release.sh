#!/usr/bin/env bash
# Tags a release of the language packages and pushes the tags; the release workflows in .github/workflows/ then test and publish
# (foreign_language_releases/README.md, "How a release goes"). Run it after foreign_language_releases/ready_releases.sh --check passed on the
# same commit.
#
#   foreign_language_releases/tag_release.sh [--dry-run] X.Y.Z [LANGUAGE...]
#
#   LANGUAGE   python javascript matlab octave java ruby csharp rust go php swift erlang stata (the names of ready_releases.sh); default: all of
#              them. octave is released with matlab (release-matlab.yml builds both), so it means the tag matlab-vX.Y.Z. R and julia are
#              refused: R's tags vX.Y.Z are made by hand with the CRAN release (R.md), and Julia's BartMachine-vX.Y.Z by TagBot (julia.md).
#   --dry-run  run every check and print the tags and the push, then stop: nothing is created or pushed
#
# Checks, all before anything is created: `git status --porcelain` is empty; `python3 scripts/sync_version.py --check` passes; X.Y is the
# major.minor of bartMachine/DESCRIPTION; every named package's manifest says X.Y.Z (Stata's X.Y.Z-beta; Go, PHP and Swift have no version in
# a file: their tag is their version); and none of the tags exists here or on origin.
#
# Tags: <language>-vX.Y.Z (go-vX.Y.Z is the trigger of release-go.yml, which makes go/vX.Y.Z itself), stata-vX.Y.Z-beta. Plain vX.Y.Z (R's)
# is never made. After a confirmation the tags are made (annotated, on HEAD) and pushed with `git push origin`: in one push when there are at
# most three, else in pushes of three, because GitHub starts no workflow for the tags of a push that creates more than three tags. Tags that
# could not be pushed are deleted again here, so that the script can simply be rerun.
#
# The whole script is one block: bash reads it all before running, so editing this file cannot break a run in progress.
{
set -u
REPO=$(cd "$(dirname "$0")/.." && pwd)
cd "$REPO" || exit 2
ALL=(python javascript matlab java ruby csharp rust go php swift erlang stata)
DRY=0
VERSION=
LANGS=()
for a in "$@"; do
    case "$a" in
        --dry-run) DRY=1 ;;
        -h | --help) sed -n '2,23p' "$0"; exit 0 ;;
        -*) echo "unknown option $a" >&2; exit 2 ;;
        *) if [ -z "$VERSION" ]; then VERSION=$a; else LANGS+=("$a"); fi ;;
    esac
done
fail() { echo "tag_release: $*" >&2; exit 1; }
[ -n "$VERSION" ] || { sed -n '2,23p' "$0" >&2; exit 2; }
echo "$VERSION" | grep -qE '^[0-9]+\.[0-9]+\.[0-9]+$' || fail "$VERSION is not a version X.Y.Z"
[ ${#LANGS[@]} -gt 0 ] || LANGS=("${ALL[@]}")

# the tag of each language, in the order given, octave folded into matlab, each once
TAGS=()
add_tag() { local t; for t in "${TAGS[@]}"; do [ "$t" = "$1" ] && return 0; done; TAGS+=("$1"); }
for l in "${LANGS[@]}"; do
    case "$l" in
        python | javascript | matlab | java | ruby | csharp | rust | go | php | swift | erlang) add_tag "$l-v$VERSION" ;;
        octave) add_tag "matlab-v$VERSION" ;;
        stata) add_tag "stata-v$VERSION-beta" ;;
        R) fail "R is not tagged here: its tag v$VERSION is made by hand with the CRAN release (foreign_language_releases/R.md)" ;;
        julia) fail "Julia is not tagged here: Registrator and TagBot make BartMachine-v$VERSION (foreign_language_releases/julia.md)" ;;
        *) fail "unknown language $l (one of: ${ALL[*]} octave)" ;;
    esac
done

# 1. a clean working tree: the tags name HEAD, which must be what was checked
status=$(git status --porcelain) || fail "git status failed"
[ -z "$status" ] || { echo "$status" >&2; fail "the working tree is not clean: commit or stash first"; }

# 2. the version copies agree with bartMachine/DESCRIPTION, and X.Y is its major.minor
python3 scripts/sync_version.py --check || fail "scripts/sync_version.py --check failed"
engine=$(sed -n 's/^Version: *//p' bartMachine/DESCRIPTION)
[ "${VERSION%.*}" = "${engine%.*}" ] || fail "$VERSION is not of the engine's major.minor: bartMachine/DESCRIPTION has $engine"

# 3. the manifests say X.Y.Z: "file|the line's pattern, its version in group 1|the version wanted"
manifests() {
    case "$1" in
        python) echo 'python/pyproject.toml|^version = "([^"]*)"$|'"$VERSION" ;;
        javascript) echo 'javascript/package.json|^  "version": "([^"]*)",$|'"$VERSION" ;;
        matlab)
            echo "matlab/+bartmachine/version.m|^v = '([^']*)';\$|$VERSION"
            echo 'matlab/octave/DESCRIPTION|^Version: *([^ ]*)$|'"$VERSION" ;;
        java) echo 'java/pom.xml|^  <version>([^<]*)</version>$|'"$VERSION" ;;
        ruby) echo 'ruby/lib/bartmachine/version.rb|^ *VERSION = "([^"]*)"\.freeze$|'"$VERSION" ;;
        csharp) echo 'csharp/src/BartMachine/BartMachine.csproj|<Version>([^<]*)</Version>|'"$VERSION" ;;
        rust)
            echo 'rust/Cargo.toml|^version = "([^"]*)"$|'"$VERSION"
            echo 'rust/bartmachine/Cargo.toml|^bartmachine-sys = \{ version = "([^"]*)"|'"$VERSION" ;;
        erlang) echo 'erlang/src/bartmachine.app.src|^ *\{vsn, "([^"]*)"\},$|'"$VERSION" ;;
        stata)
            echo 'stata/_bartmachine_load.ado|^    local wanted "([^"]*)"$|'"$VERSION-beta"
            echo 'stata/bartmachine.pkg|^d bartmachine ([^:]*):|'"$VERSION-beta" ;;
        go | php | swift) ;;   # no version in a file
    esac
}
bad=0
for t in "${TAGS[@]}"; do
    l=${t%%-v*}
    while IFS='|' read -r file pattern want; do
        [ -n "$file" ] || continue
        p=${pattern#^}; p=${p%\$}
        got=$(grep -m1 -E "$pattern" "$file" | sed -E "s#^.*$p.*\$#\\1#")
        if [ "$got" = "$want" ]; then
            printf '  %-11s %-42s %s\n' "$l" "$file" "$got"
        else
            echo "tag_release: $file says '${got:-nothing}', the tag $t needs $want" >&2
            bad=1
        fi
    done < <(manifests "$l")
done
[ "$bad" = 0 ] || fail "a manifest disagrees with $VERSION: set its version, commit, rerun ready_releases.sh --check"

# 4. no tag exists yet, here or on origin (a pushed tag starts a publication: it is never moved)
remote=$(git ls-remote --tags origin) || fail "cannot list the tags of origin"
for t in "${TAGS[@]}"; do
    git rev-parse -q --verify "refs/tags/$t" > /dev/null && fail "the tag $t exists here already"
    echo "$remote" | grep -q "[[:space:]]refs/tags/$t\$" && fail "the tag $t exists on origin already"
done
git branch -r --contains HEAD 2>/dev/null | grep -q . ||
    echo "tag_release: note: no branch of origin contains HEAD ($(git rev-parse --short HEAD)); the tags push it, but push the branch too" >&2

# the pushes: one if at most three tags, else groups of three (GitHub creates no push event for a push of more than three tags)
PUSHES=()
group=()
for t in "${TAGS[@]}"; do
    group+=("refs/tags/$t")
    if [ ${#group[@]} = 3 ]; then PUSHES+=("${group[*]}"); group=(); fi
done
[ ${#group[@]} = 0 ] || PUSHES+=("${group[*]}")

echo
echo "HEAD: $(git log -1 --format='%h %s')"
echo "tags to create on HEAD and push to origin ($(git remote get-url origin)):"
printf '  %s\n' "${TAGS[@]}"
for p in "${PUSHES[@]}"; do echo "  git push origin $p"; done
if [ "$DRY" = 1 ]; then
    echo "dry run: nothing created or pushed"
    exit 0
fi
read -r -p "Create and push these ${#TAGS[@]} tags? [y/N] " answer
case "$answer" in y | Y | yes) ;; *) echo "nothing done"; exit 1 ;; esac

for t in "${TAGS[@]}"; do
    l=${t%%-v*}
    git tag -a "$t" -m "bartmachine ${t#*-v} for $l" || fail "git tag $t failed"
done
pushed=()
for p in "${PUSHES[@]}"; do
    # shellcheck disable=SC2086  # $p is a list of refs without spaces
    if git push origin $p; then
        for r in $p; do pushed+=("${r#refs/tags/}"); done
    else
        echo "tag_release: git push origin $p failed" >&2
        for t in "${TAGS[@]}"; do
            case " ${pushed[*]:-} " in *" $t "*) ;; *) git tag -d "$t" > /dev/null && echo "deleted the local tag $t (not pushed)" ;; esac
        done
        [ ${#pushed[@]} = 0 ] || echo "pushed already, and starting their workflows: ${pushed[*]}" >&2
        exit 1
    fi
done
echo "pushed: ${TAGS[*]}"
echo "the release workflows: https://github.com/kapelner/bartMachine/actions"
exit 0
}
