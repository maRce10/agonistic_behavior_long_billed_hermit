#!/usr/bin/env bash
# One-time setup: switch GitHub Pages to "GitHub Actions" (needs `gh auth login`).
repo="maRce10/long-billed_hermit_dear_enemy"
gh api -X POST "repos/$repo/pages" -f build_type=workflow 2>/dev/null \
  || gh api -X PUT "repos/$repo/pages" -f build_type=workflow
gh workflow run publish.yml --repo "$repo"
echo "Site: https://marce10.github.io/long-billed_hermit_dear_enemy/"
