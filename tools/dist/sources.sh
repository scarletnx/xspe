#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# sources.sh - the sources that a package carries, as one git bundle of main (#6837): any git opens it with
# `git clone xspe.bundle`, and the menu unpacks it where there is no network (tools/gui/sync.c).
#
#   whole  main with its whole history: the nightlies'
#   slim   one commit with main's files but for those that no package is made from, which dist.yml's paths-ignore says:
#          the edge builds'. It is no commit of main's, and its last line names the one it was made from,
#          "Slim-Of: <commit>"
#
# usage: sources.sh whole|slim OUT.bundle [REV]      REV: the commit, HEAD
# whole needs a repository with the whole history. The same commit gives the same slim bundle.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
die() {
	echo "sources.sh: $*" >&2
	exit 1
}
[ $# -ge 2 ] || die "usage: sources.sh whole|slim OUT.bundle [REV]"
kind=$1 out=$2 rev=${3:-HEAD}
src() { git -c safe.directory="$root" -C "$root" "$@"; }
full=$(src rev-parse --verify "$rev^{commit}") || die "$rev: not a commit"
work=$(mktemp -d "${TMPDIR:-/tmp}/xspe-sources.XXXXXX")
trap 'rm -rf "$work"' EXIT
# a repository of its own over the objects of this one: the bundle's branch is main, whatever is checked out here
git init -q --bare "$work/git"
src rev-parse --path-format=absolute --git-path objects >"$work/git/objects/info/alternates"
bundle() { git -c safe.directory="$work/git" -C "$work/git" "$@"; }
case $kind in
whole)
	[ "$(src rev-parse --is-shallow-repository)" = false ] || die "whole: this repository has no whole history (a shallow clone)"
	commit=$full
	;;
slim)
	src show "$full:.github/workflows/dist.yml" | sed -n "s/^ *paths-ignore: \[\(.*\)\]\$/\1/p" | tr -d "' " | tr ',' '\n' |
		sed 's#/\*\*$#/#' >"$work/without"
	[ -s "$work/without" ] || die "slim: .github/workflows/dist.yml at $full has no paths-ignore"
	src ls-tree -r "$full" | awk -F '\t' 'NR == FNR { out[$0]; next }
		{ for (p in out) if ($2 == p || (p ~ /\/$/ && index($2, p) == 1)) next; print }' "$work/without" - >"$work/files"
	GIT_INDEX_FILE=$work/index bundle update-index --index-info <"$work/files"
	tree=$(GIT_INDEX_FILE=$work/index bundle write-tree)
	date=$(src show -s --format=%ct "$full")
	commit=$(printf 'main at %.12s, without the files that no package is made from\n\nSlim-Of: %s\n' "$full" "$full" |
		GIT_AUTHOR_NAME=xspe GIT_AUTHOR_EMAIL=packages@xspe.invalid GIT_AUTHOR_DATE="$date +0000" \
			GIT_COMMITTER_NAME=xspe GIT_COMMITTER_EMAIL=packages@xspe.invalid GIT_COMMITTER_DATE="$date +0000" \
			git -c safe.directory="$work/git" -c commit.gpgsign=false -C "$work/git" commit-tree "$tree")
	;;
*) die "$kind: whole or slim" ;;
esac
bundle update-ref refs/heads/main "$commit"
bundle symbolic-ref HEAD refs/heads/main
# packed anew: half the size of what a clone brings
bundle repack -q -a -d -f --window=100 --depth=50
rm -f "$work/git/objects/info/alternates"
mkdir -p "$(dirname "$out")"
bundle bundle create -q "$work/xspe.bundle" HEAD refs/heads/main
bundle bundle verify -q "$work/xspe.bundle"
mv "$work/xspe.bundle" "$out"
echo "sources.sh: $out: $kind, main at $full, $(($(wc -c <"$out") / 1000000)) MB"
