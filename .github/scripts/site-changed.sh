#!/usr/bin/env bash
# Decide whether a pull request touches anything that can change the built
# site. Writes `site=true` or `site=false` to $GITHUB_OUTPUT.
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

# The files endpoint caps at 3000 entries; a PR that big just builds.
paths="$(gh api --paginate "repos/${GITHUB_REPOSITORY}/pulls/${PR_NUMBER}/files" \
  --jq '.[] | .filename, (.previous_filename // empty)')"
count="$(grep -c . <<<"$paths" || true)"

site=false
if [ "$count" -ge 3000 ]; then
  site=true
else
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    if affects_site "$path"; then
      echo "Site change: ${path}"
      site=true
      break
    fi
  done <<<"$paths"
fi

echo "site=${site}" >>"$GITHUB_OUTPUT"
echo "site=${site} (${count} changed paths)"
