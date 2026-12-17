#!/usr/bin/env bash
# Publish the HTML book (bs4_book) to GitHub Pages: repo MichielNoback/rbook, branch gh-pages
# (https://michielnoback.github.io/rbook/).
#
# Usage: tools/publish.sh prepare   clean build, copy _book/ into the site clone, show what changes
#        tools/publish.sh commit    commit the prepared site + tag it (asks for "yes")
#        tools/publish.sh push      push gh-pages and the tags of both repos (asks for "yes")
#        tools/publish.sh zip       exam copy: zip the committed site (its publish tag) into dist/ and test it offline
#        tools/publish.sh status    show the clone's state and the publish tags
#
# Rollback: every publish gets the tag publish-YYYYMMDD-HHMM, in the site clone (the published commit) and in this
# repo (the source commit it was built from). The first publish also tags the site as it was before
# (site-before-<tag>). To roll back: in the site clone, `git checkout gh-pages && git reset --hard <old tag>` and
# `git push --force-with-lease origin gh-pages` (after a confirmation of your own).
#
# Parameters:
#   RBOOK_SITE_DIR  path of the local clone of the site repo (default ../rbook_site, a sibling of this repo).
#                   A global setting with an env override: another machine may keep the clone elsewhere.
#   DAVUR_DIST_DIR  where the exam zip is written (default dist/ in this repo, git-ignored).
#   SITE_REPO, SITE_BRANCH: fixed by the design (the live site), hard-coded below.
set -euo pipefail

SITE_REPO="https://github.com/MichielNoback/rbook.git"   # the repo GitHub Pages serves the book from
SITE_BRANCH="gh-pages"                                  # the served branch; 'main' is a stale 2023 copy, left alone
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
SITE_DIR="${RBOOK_SITE_DIR:-$ROOT/../rbook_site}"
DIST_DIR="${DAVUR_DIST_DIR:-$ROOT/dist}"
STATE="$ROOT/logs/publish.state"                        # tag name of the prepared (not yet committed) publish

# git on the site clone: store the built files byte for byte (the user's global autocrlf=input + safecrlf=true
# refuses data files with CRLF line endings, which the book offers for download as they are).
site_git() { git -C "$SITE_DIR" -c core.autocrlf=false -c core.safecrlf=false "$@"; }
say() { echo "publish: $*"; }
die() { echo "publish: ERROR: $*" >&2; exit 1; }
confirm() {  # confirm "question": only the literal answer "yes" continues
    local answer; read -r -p "$1 Type yes to continue: " answer || true
    [[ "$answer" == "yes" ]] || die "not confirmed, nothing done"
}

ensure_clone() {
    if [[ ! -d "$SITE_DIR/.git" ]]; then
        say "cloning $SITE_REPO ($SITE_BRANCH) into $SITE_DIR"
        git clone --branch "$SITE_BRANCH" "$SITE_REPO" "$SITE_DIR"
    fi
    SITE_DIR="$(cd "$SITE_DIR" && pwd)"
    local branch; branch="$(git -C "$SITE_DIR" rev-parse --abbrev-ref HEAD)"
    [[ "$branch" == "$SITE_BRANCH" ]] || die "$SITE_DIR is on branch '$branch', expected '$SITE_BRANCH'"
}

cmd_prepare() {
    [[ -z "$(git -C "$ROOT" status --porcelain)" ]] || die "uncommitted changes in $ROOT: commit first, so the tag names the built source"
    ensure_clone
    [[ -z "$(site_git status --porcelain)" ]] || die "uncommitted changes in $SITE_DIR (an earlier prepare? run commit, or 'git -C $SITE_DIR checkout . && git -C $SITE_DIR clean -fd')"
    say "updating the clone"
    git -C "$SITE_DIR" pull --ff-only --quiet

    # Clean build: a stale _book/ keeps pages of renamed chapters.
    say "clean build (bs4_book), detached with watcher; follow logs/build.watch.log"
    rm -rf "$ROOT/_book" "$ROOT/_bookdown_files"
    local before; before=$(wc -l < "$ROOT/logs/build-summary.txt" 2>/dev/null || echo 0)
    rm -f "$ROOT/logs/build.exit"
    "$ROOT/tools/launch.sh" build Rscript tools/build_book.R bs4_book
    until [[ -f "$ROOT/logs/build.exit" ]]; do sleep 10; done
    local new; new=$(tail -n +"$((before + 1))" "$ROOT/logs/build-summary.txt")
    echo "$new"
    grep -q "bs4_book   OK" <<< "$new" || die "the build failed, see logs/build.log"
    [[ -f "$ROOT/_book/index.html" ]] || die "no _book/index.html"

    say "copying _book/ into $SITE_DIR (files not in the book are removed; .git is kept)"
    rsync -a --delete --exclude ".git" "$ROOT/_book/" "$SITE_DIR/"
    touch "$SITE_DIR/.nojekyll"   # serve the files as they are (no Jekyll processing)
    find "$SITE_DIR" -name .DS_Store -not -path "*/.git/*" -delete   # macOS Finder files are not part of the book

    local tag; tag="publish-$(date +%Y%m%d-%H%M)"
    echo "$tag" > "$STATE"
    site_git add -A
    say "changes for $tag (source commit $(git -C "$ROOT" rev-parse --short HEAD)):"
    site_git diff --cached --stat | tail -1
    echo "  added:    $(site_git diff --cached --name-only --diff-filter=A | wc -l | tr -d ' ') files"
    echo "  removed:  $(site_git diff --cached --name-only --diff-filter=D | wc -l | tr -d ' ') files"
    echo "  modified: $(site_git diff --cached --name-only --diff-filter=M | wc -l | tr -d ' ') files"
    echo "  removed pages:"; site_git diff --cached --name-only --diff-filter=D -- '*.html' | sed 's/^/    /'
    echo "  new pages:";     site_git diff --cached --name-only --diff-filter=A -- '*.html' | sed 's/^/    /'
    echo "  book size: $(du -sh "$ROOT/_book" | cut -f1)"
    say "preview: open $SITE_DIR/index.html; then: tools/publish.sh commit"
}

cmd_commit() {
    ensure_clone
    [[ -f "$STATE" ]] || die "nothing prepared (run: tools/publish.sh prepare)"
    local tag src; tag="$(cat "$STATE")"; src="$(git -C "$ROOT" rev-parse --short HEAD)"
    [[ -n "$(site_git status --porcelain)" ]] || die "no changes in $SITE_DIR"
    confirm "Commit the prepared site as $tag (source $src)?"
    # Rollback point for the site as it was before the first scripted publish.
    if [[ -z "$(git -C "$SITE_DIR" tag -l 'publish-*')" ]]; then
        site_git tag -a "site-before-$tag" -m "Site before $tag" HEAD
        say "tagged the previous site state as site-before-$tag"
    fi
    site_git add -A
    site_git commit --quiet -m "Publish book build $tag from davur_ebook $src"
    site_git tag -a "$tag" -m "Book build from davur_ebook $src"
    git -C "$ROOT" tag -a "$tag" -m "Source of the site build $tag (rbook gh-pages)"
    rm -f "$STATE"
    say "committed and tagged $tag in both repos; next: tools/publish.sh push"
}

cmd_push() {
    ensure_clone
    local ahead; ahead=$(git -C "$SITE_DIR" rev-list --count "origin/$SITE_BRANCH..HEAD")
    [[ "$ahead" -gt 0 ]] || die "nothing to push"
    git -C "$SITE_DIR" log --oneline "origin/$SITE_BRANCH..HEAD"
    confirm "Push $ahead commit(s) to $SITE_REPO ($SITE_BRANCH), making them public, plus the tags of both repos?"
    git -C "$SITE_DIR" push origin "$SITE_BRANCH"
    git -C "$SITE_DIR" push origin --tags
    git -C "$ROOT" push origin --tags
    say "pushed; GitHub Pages updates the site in a minute or two"
}

# Exam copy (offline, opened via file://): the site exactly as committed and tagged, so the zip, the live site and
# the tagged source belong together. Unpacks to one folder davur-book-<tag>/ with index.html at its top.
cmd_zip() {
    ensure_clone
    [[ -z "$(site_git status --porcelain)" ]] || die "uncommitted changes in $SITE_DIR: run tools/publish.sh commit first"
    local tag; tag="$(git -C "$SITE_DIR" tag --points-at HEAD -l 'publish-*' | sort | tail -1)"
    [[ -n "$tag" ]] || die "the site clone's HEAD has no publish tag: prepare + commit a publish first"
    local name="davur-book-${tag#publish-}" zip
    mkdir -p "$DIST_DIR"
    zip="$(cd "$DIST_DIR" && pwd)/$name.zip"
    say "writing $zip (site commit $(git -C "$SITE_DIR" rev-parse --short HEAD), tag $tag)"
    site_git archive --format=zip --prefix="$name/" -o "$zip" HEAD -- . ':(exclude).nojekyll'
    echo "  size: $(du -h "$zip" | cut -f1), files: $(unzip -Z1 "$zip" | grep -vc '/$')"

    say "testing the unpacked zip offline (tools/test_offline.R)"
    local tmp; tmp="$(mktemp -d)"
    unzip -q "$zip" -d "$tmp"
    local status=0
    (cd "$ROOT" && Rscript tools/test_offline.R "$tmp/$name" > /dev/null 2>&1) || status=$?
    rm -r "$tmp"
    if [[ $status -ne 0 ]]; then
        grep '^FAIL' "$ROOT/logs/test-offline.txt" | head -10 | sed 's/^/  /'
        echo "  ... $(grep -c '^FAIL' "$ROOT/logs/test-offline.txt") failure(s) in total"
        rm -f "$zip"
        die "offline test of the zip failed (logs/test-offline.txt); the zip is not fit for the exam and was removed"
    fi
    grep -v '^FAIL' "$ROOT/logs/test-offline.txt" | tail -n +2 | sed 's/^/  /'
    say "exam copy OK: $zip (students unpack it and open $name/index.html)"
}

cmd_status() {
    ensure_clone
    git -C "$SITE_DIR" status --short --branch | head -5
    echo "site tags:";   git -C "$SITE_DIR" tag -l 'publish-*' 'site-before-*' | sed 's/^/  /'
    echo "source tags:"; git -C "$ROOT" tag -l 'publish-*' | sed 's/^/  /'
    [[ -f "$STATE" ]] && echo "prepared, not committed: $(cat "$STATE")" || true
}

case "${1:-}" in
    prepare) cmd_prepare ;;
    commit)  cmd_commit ;;
    push)    cmd_push ;;
    zip)     cmd_zip ;;
    status)  cmd_status ;;
    *) sed -n '2,20p' "$0"; exit 2 ;;
esac
