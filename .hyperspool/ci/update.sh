#!/usr/bin/env bash
# Updates world's release pins and flake inputs on the automatic-updates branch,
# opens a pull request for them and arms auto-merge. Runs in a checkout of main,
# as the Void Commander Brain Freeze app, whose key is the world-updater
# connection.
set -euo pipefail
app_id=1073609
installation=57780546
repo=johnae/world
branch=automatic-updates
cache=https://nixcache.9000.dev
title="chore(auto): update flake inputs"

openssl() { nix run nixpkgs#openssl -- "$@"; }
gh() { nix run nixpkgs#gh -- "$@"; }
b64() { openssl base64 -A | tr '+/' '-_' | tr -d '='; }

# An installation token lasts an hour, minted from a ten minute JWT.
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
# The key may be stored as PEM text, with its newlines escaped, or base64'd.
jq -r 'if (.value | type) == "string" then .value else .value.private_key end
  | gsub("\\\\n"; "\n") | gsub("\r"; "")' \
  "$HYPERSPOOL_CONNECTION_WORLD_UPDATER" > "$dir/app.pem"
if ! grep -q -- '-----BEGIN' "$dir/app.pem"; then
  tr -d ' \n' < "$dir/app.pem" | base64 -d > "$dir/decoded.pem"
  mv "$dir/decoded.pem" "$dir/app.pem"
fi
echo "app key: $(grep -m1 -- '-----BEGIN' "$dir/app.pem" || echo 'no PEM header'), $(wc -l < "$dir/app.pem") lines"
now=$(date +%s)
header=$(printf '%s' '{"alg":"RS256","typ":"JWT"}' | b64)
claims=$(printf '{"iat":%d,"exp":%d,"iss":"%s"}' "$((now - 60))" "$((now + 540))" "$app_id" | b64)
signature=$(printf '%s.%s' "$header" "$claims" | openssl dgst -sha256 -sign "$dir/app.pem" -binary | b64)
GH_TOKEN=$(curl -fsS --retry 3 -X POST \
  -H "Authorization: Bearer $header.$claims.$signature" \
  -H "Accept: application/vnd.github+json" \
  "https://api.github.com/app/installations/$installation/access_tokens" | jq -r .token)
export GH_TOKEN

# gh-release-update and nix's github: inputs both hit GitHub's API, which
# rate-limits the runners' shared address without a token.
export NIX_CONFIG="accept-flake-config = true
extra-substituters = $cache
extra-trusted-public-keys = nixcache.9000.dev:MNr2kidQv9GfkQKUarqdpaufX7JMMSixX/cdlS5i5i0=
access-tokens = github.com=$GH_TOKEN
${NIX_CONFIG:-}"

git checkout -q -B "$branch"
nix run .#world -- gh-release-update
nix flake update
if [ -z "$(git status --porcelain)" ]; then
  echo "everything is current"
  exit 0
fi

# The token stays out of the remote URL, so it can't show up in a log line.
git config credential.helper '!f() { echo username=x-access-token; echo "password=$GH_TOKEN"; }; f'
git config user.name "void-commander-brain-freeze[bot]"
git config user.email "void-commander-brain-freeze[bot]@users.noreply.github.com"
git commit -qam "$title"
git push -qf "https://github.com/$repo.git" "HEAD:refs/heads/$branch"

pr=$(gh pr list -R "$repo" --head "$branch" --json number --jq '.[0].number // empty')
if [ -z "$pr" ]; then
  url=$(gh pr create -R "$repo" -H "$branch" -B main \
    -t "$title" -b "Automated flake input update.")
  pr=${url##*/}
  echo "opened $url"
else
  echo "pushed onto #$pr"
fi
gh pr merge -R "$repo" --auto -d -s "$pr"
