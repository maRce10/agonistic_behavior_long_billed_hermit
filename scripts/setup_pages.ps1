# One-time setup: switch GitHub Pages to "GitHub Actions" for this repo.
# Needs the GitHub CLI (https://cli.github.com) logged in as the repo owner: gh auth login
$repo = "maRce10/agonistic_behavior_long_billed_hermit"
gh api -X POST "repos/$repo/pages" -f build_type=workflow 2>$null
if ($LASTEXITCODE -ne 0) { gh api -X PUT "repos/$repo/pages" -f build_type=workflow }  # already exists -> update
gh workflow run publish.yml --repo $repo
Write-Host "Done. Site: https://marce10.github.io/agonistic_behavior_long_billed_hermit/"
