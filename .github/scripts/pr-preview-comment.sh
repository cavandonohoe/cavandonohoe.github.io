#!/usr/bin/env bash
# Build the PR preview comment body: the preview root URL plus every file the
# PR changes. Each file gets a link to its rendered page in the preview (when
# the build produced one) and a link that jumps straight to its diff.
#
# Required env:
#   GH_TOKEN, GITHUB_REPOSITORY, PR_NUMBER
#   SITE_DIR   - built site directory (the downloaded _site artifact)
#   OUT_FILE   - where to write the markdown body
set -euo pipefail

: "${GH_TOKEN:?GH_TOKEN is required}"
: "${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is required}"
: "${PR_NUMBER:?PR_NUMBER is required}"
: "${SITE_DIR:?SITE_DIR is required}"
: "${OUT_FILE:?OUT_FILE is required}"

owner="${GITHUB_REPOSITORY%%/*}"
preview_base="https://${owner}.github.io/pr-${PR_NUMBER}"
pr_url="https://github.com/${GITHUB_REPOSITORY}/pull/${PR_NUMBER}"

# Comment bodies cap at 65536 chars; stop listing well before that.
max_files=300

# Print the site-relative path of the page a source file publishes to, if the
# build produced one.
rendered_path() {
  local path="$1" candidate
  case "$path" in
    *.Rmd | *.rmd | *.md) candidate="${path%.*}.html" ;;
    *) candidate="$path" ;;
  esac
  if [ -f "${SITE_DIR}/${candidate}" ]; then
    echo "$candidate"
  elif [ -f "${SITE_DIR}/${candidate}/index.html" ]; then
    echo "${candidate}/"
  fi
}

files_json="$(gh api --paginate "repos/${GITHUB_REPOSITORY}/pulls/${PR_NUMBER}/files" \
  --jq '.[] | {filename, status, previous_filename}' | jq -s '.')"
total="$(jq 'length' <<<"$files_json")"

{
  echo "🚀 Preview: ${preview_base}/"
  echo
  echo "### Changed files (${total})"
  echo
  echo "| File | Status | Preview | Diff |"
  echo "|---|---|---|---|"

  jq -r '.[] | [.filename, .status, (.previous_filename // "")] | @tsv' <<<"$files_json" |
    head -n "$max_files" |
    while IFS=$'\t' read -r file status previous; do
      anchor="$(printf '%s' "$file" | sha256sum | cut -d' ' -f1)"
      diff_link="[diff](${pr_url}/files#diff-${anchor})"

      preview_link="-"
      if [ "$status" != "removed" ]; then
        page="$(rendered_path "$file")"
        if [ -n "$page" ]; then
          preview_link="[view](${preview_base}/${page})"
        fi
      fi

      label="\`${file}\`"
      if [ -n "$previous" ]; then
        label="\`${previous}\` → \`${file}\`"
      fi

      echo "| ${label} | ${status} | ${preview_link} | ${diff_link} |"
    done

  if [ "$total" -gt "$max_files" ]; then
    echo
    echo "_…and $((total - max_files)) more. See the [full file list](${pr_url}/files)._"
  fi
} >"$OUT_FILE"
