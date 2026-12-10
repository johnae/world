#!/usr/bin/env bash
# Publishes vega's containerDisk to the registry, tagged by its store hash so a
# node pulls it only when it changed. The tag comes from evaluating, so an
# image already published isn't built again. Needs the registry connection.
set -euo pipefail
export NIX_CONFIG="accept-flake-config = true
extra-substituters = https://nixcache.9000.dev
extra-trusted-public-keys = nixcache.9000.dev:MNr2kidQv9GfkQKUarqdpaufX7JMMSixX/cdlS5i5i0=
${NIX_CONFIG:-}"
attr=.#packages.x86_64-linux.vega-containerdisk
dest=registry.9000.dev/vega-containerdisk
tag=$(basename "$(nix eval --raw "$attr.outPath")" | cut -d- -f1)
REGISTRY_USER=$(jq -r .value.username "$HYPERSPOOL_CONNECTION_REGISTRY")
REGISTRY_PASS=$(jq -r .value.password "$HYPERSPOOL_CONNECTION_REGISTRY")
export REGISTRY_USER REGISTRY_PASS

# nixpkgs' skopeo ships no trust policy.
install -d -m 755 "$HOME/.config/containers"
printf '{"default":[{"type":"insecureAcceptAnything"}]}\n' > "$HOME/.config/containers/policy.json"
skopeo() { nix shell nixpkgs#skopeo -c skopeo "$@"; }

if skopeo inspect --creds "$REGISTRY_USER:$REGISTRY_PASS" "docker://$dest:$tag" > /dev/null 2>&1; then
  echo "$dest:$tag is published already"
  exit 0
fi
# streamLayeredImage builds a script that writes the docker archive, and
# skopeo has to seek in it, so it goes to a file once.
stream=$(nix build --no-link --print-out-paths "$attr")
archive=$(mktemp)
trap 'rm -f "$archive"' EXIT
"$stream" > "$archive"
skopeo copy --dest-creds "$REGISTRY_USER:$REGISTRY_PASS" \
  "docker-archive:$archive" "docker://$dest:$tag"
echo "published $dest:$tag"
