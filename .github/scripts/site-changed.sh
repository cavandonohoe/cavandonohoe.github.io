#!/usr/bin/env bash
# Decide whether a pull request touches anything that can change the built
# site, and which pages Lighthouse should audit. Writes to $GITHUB_OUTPUT:
#   site=true|false
#   lighthouse_pages=<space-separated site paths, e.g. "/about.html">
#
# Lighthouse gets the root pages the PR changes. If anything else on the site
# changed too (CSS, data, _site.yml, a shared header...), which can touch any
# page, it also gets the default set from .github/lighthouserc.cjs. Capped at
# LIGHTHOUSE_MAX_PAGES so a big PR doesn't audit for ages.
#
# Works from an ignore list of paths known not to affect the rendered site
# (CI config, tests, docs, Python helpers, Markdown outside the repo root,
# which the site build does not render). Any other changed path, including
# a removed or renamed one, counts as a site change, so a new kind of file
# defaults to building.
#
# Required env: GH_TOKEN, GITHUB_REPOSITORY, PR_NUMBER, GITHUB_OUTPUT
set -euo pipefail

: "${GH_TOKEN:?GH_TOKEN is required}"
: "${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is required}"
: "${PR_NUMBER:?PR_NUMBER is required}"
: "${GITHUB_OUTPUT:?GITHUB_OUTPUT is required}"

max_pages="${LIGHTHOUSE_MAX_PAGES:-8}"
default_pages="/index.html /about.html /cv.html /best_picture_nominees.html /sp500.html"

affects_site() {
  case "$1" in
    # Files the preview build and its checks run on: changing them should
    # exercise a real build.
    .github/workflows/pages-branch-previews.yml | .github/workflows/lighthouse.yml | \
      .github/actions/* | .github/lighthouserc.cjs | .github/scripts/*)
      return 0 ;;
    # Not published, or published only as raw copies nobody visits.
    .github/* | .githooks/* | tests/* | docs/* | tools/* | private/* | _archive/* | \
      images/readme/* | README.Rmd | README.md | .typos.toml | .lintr | .gitignore | \
      .gitattributes | .Rbuildignore | .renvignore | *.py | */*.md)
      return 1 ;;
    *)
      return 0 ;;
  esac
}

# Print the site path a changed file publishes as a page, if it is one: a
# root-level Rmd/md/html. render_site() skips files starting with "_".
page_for() {
  case "$1" in
    */* | _* | README.Rmd | README.md) return 0 ;;
    *.Rmd | *.rmd | *.md) echo "/${1%.*}.html" ;;
    *.html) echo "/$1" ;;
  esac
}

# The files endpoint caps at 3000 entries; a PR that big just builds.
files="$(gh api --paginate "repos/${GITHUB_REPOSITORY}/pulls/${PR_NUMBER}/files" \
  --jq '.[] | [.filename, .status, (.previous_filename // "")] | @tsv')"
count="$(grep -c . <<<"$files" || true)"

site=false
shared=false
pages=""
if [ "$count" -ge 3000 ]; then
  site=true
  shared=true
else
  while IFS=$'\t' read -r file status previous; do
    [ -n "$file" ] || continue
    for path in "$file" $previous; do
      affects_site "$path" || continue
      site=true
      page="$(page_for "$path")"
      if [ -n "$page" ] && [ "$path" = "$file" ] && [ "$status" != "removed" ]; then
        pages="${pages} ${page}"
      elif [ -z "$page" ]; then
        echo "Shared site change: ${path}"
        shared=true
      fi
    done
  done <<<"$files"
fi

if [ "$shared" = "true" ] || [ -z "$pages" ]; then
  pages="${pages} ${default_pages}"
fi
# De-duplicate, keep first-seen order (changed pages first), cap.
lighthouse_pages="$(tr ' ' '\n' <<<"$pages" | awk 'NF && !seen[$0]++' |
  head -n "$max_pages" | paste -sd' ' -)"

{
  echo "site=${site}"
  echo "lighthouse_pages=${lighthouse_pages}"
} >>"$GITHUB_OUTPUT"
echo "site=${site} (${count} changed files)"
echo "lighthouse_pages=${lighthouse_pages}"
