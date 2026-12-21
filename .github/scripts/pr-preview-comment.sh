#!/usr/bin/env bash
# Build the PR preview comment body: the preview root URL plus every file the
# PR changes. Each file gets a link to its rendered page in the preview (when
# the build produced one) and a link that jumps straight to its diff.
#
# Required env:
#   GH_TOKEN, GITHUB_REPOSITORY, PR_NUMBER
#   OUT_FILE   - where to write the markdown body
#   SITE_DIR   - built site directory (the downloaded _site artifact); not
#                needed when NO_PREVIEW=true
# Optional env:
#   NO_PREVIEW - "true" when no site files changed and the build was skipped
set -euo pipefail

: "${GH_TOKEN:?GH_TOKEN is required}"
: "${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is required}"
: "${PR_NUMBER:?PR_NUMBER is required}"
: "${OUT_FILE:?OUT_FILE is required}"
no_preview="${NO_PREVIEW:-false}"
if [ "$no_preview" != "true" ]; then
  : "${SITE_DIR:?SITE_DIR is required}"
fi

owner="${GITHUB_REPOSITORY%%/*}"
preview_base="https://${owner}.github.io/pr-${PR_NUMBER}"
pr_url="https://github.com/${GITHUB_REPOSITORY}/pull/${PR_NUMBER}"

# Comment bodies cap at 65536 chars; stop listing well before that.
max_files=300

# Print the site-relative path of the page a source file publishes to, if the
# build produced one. The build copies every file into the site, so only pages
# and web assets get a link; a raw R script in the preview isn't worth a click.
rendered_path() {
  local path="$1" candidate
  case "$path" in
    *.Rmd | *.rmd | *.md) candidate="${path%.*}.html" ;;
    *.html | *.css | *.js | *.png | *.jpg | *.jpeg | *.gif | *.svg | *.webp | *.ico | *.pdf)
      candidate="$path" ;;
    *) return 0 ;;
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
  if [ "$no_preview" = "true" ]; then
    echo "No site files changed, so the site build and preview were skipped."
  else
    echo "🚀 Preview: ${preview_base}/"
  fi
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
      if [ "$no_preview" != "true" ] && [ "$status" != "removed" ]; then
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
