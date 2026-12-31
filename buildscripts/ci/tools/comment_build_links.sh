#!/usr/bin/env bash
#
# Creates and updates a comment on a pull request with up to date download links
# to the build artifacts

set -euo pipefail

SHA="$1"
REPO="$GITHUB_REPOSITORY"
MARKER='<!-- build-links -->'

RUNS=$(gh api "repos/$REPO/actions/runs?head_sha=$SHA&event=pull_request&per_page=100" --jq '.workflow_runs')

BRANCH=$(jq --raw-output '.[0] | "\(.head_repository.owner.login):\(.head_branch)"' <<< "$RUNS")
PR=$(gh api --method GET "repos/$REPO/pulls" -f state=open -f head="$BRANCH" \
    --jq "map(select(.head.sha == \"$SHA\"))[0].number // empty")
test -n "$PR" || { echo "no open pull request has $SHA as its head"; exit 0; }

BUILDING=$(jq '[.[] | select(.status != "completed") | .name]' <<< "$RUNS")

# Artifacts are named AU4_<build number>_<Lin|Mac|Win>_<arch>_<PR number>_<PR title>.
LINKS=$(jq '.[].id' <<< "$RUNS" \
    | while read -r run; do
        gh api "repos/$REPO/actions/runs/$run/artifacts?per_page=100" --jq '.artifacts[] | select(.expired | not)'
    done \
    | jq --slurp --raw-output --arg repo "$REPO" --arg pr "$PR" --argjson building "$BUILDING" '
        map(. + (.name | capture("^AU4_[0-9]+_(?<os>Lin|Mac|Win)_(?<arch>[A-Za-z0-9_]+?)_" + $pr + "_")))
        | group_by(.os + .arch) | map(max_by(.id)) as $builds
        | ["universal", "x86_64", "aarch64", "arm64"] as $order
        | (["Lin", "Linux"], ["Win", "Windows"], ["Mac", "macOS"]) as [$os, $label]
        | [$builds[] | select(.os == $os)]
        | sort_by(.arch as $arch | $order | index($arch) // length)
        | map("[\\[ \(.arch) \(.size_in_bytes / 1048576 | floor) MB \\]]"
            + "(https://github.com/\($repo)/actions/runs/\(.workflow_run.id)/artifacts/\(.id))")
        | "- \($label): " + if length > 0 then join(" ")
            elif $building | index("[AU4] Build: \($label)") then "in progress"
            else "not available" end')

BODY="$MARKER
Latest builds [${SHA:0:7}]:

$LINKS"

if [ -n "${DRY_RUN:-}" ]; then
    echo "$BODY"
    exit 0
fi

COMMENT=$(gh api "repos/$REPO/issues/$PR/comments" --paginate --slurp \
    | jq --raw-output --arg marker "$MARKER" '[.[][] | select(.body | startswith($marker))][0].id // empty')

if [ -n "$COMMENT" ]; then
    gh api --silent --method PATCH "repos/$REPO/issues/comments/$COMMENT" -f body="$BODY"
else
    gh api --silent --method POST "repos/$REPO/issues/$PR/comments" -f body="$BODY"
fi
