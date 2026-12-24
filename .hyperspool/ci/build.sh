#!/usr/bin/env bash
# Builds what nixcache.9000.dev doesn't have yet of world's hosts and packages
# for SYSTEM, so a run with nothing new builds and downloads nothing. With the
# nixcache-upload and nixcache-signing-key connections, which only main gets,
# it uploads each path as soon as it's built, then the flake's inputs, so
# runners fetch those from the cache and not from GitHub's rate-limited API. A
# run that times out still leaves what it built in the cache.
set -euo pipefail
system=${1:?usage: build.sh x86_64-linux|aarch64-darwin}
cache=https://nixcache.9000.dev
# Unpacking big sources opens many files at once, past the low soft limit some
# runners start steps with.
ulimit -n "$(ulimit -Hn)" 2>/dev/null || ulimit -n 10240 2>/dev/null || true
# On a hosted runner, 8 cores and 24 GB, eight builds of eight threads each run it
# out of memory until it stops answering and is given up on.
jobs=auto cores=0
if [ "$system" = x86_64-linux ]; then jobs=4 cores=4; fi
export NIX_CONFIG="accept-flake-config = true
max-jobs = $jobs
cores = $cores
extra-substituters = $cache
extra-trusted-public-keys = nixcache.9000.dev:MNr2kidQv9GfkQKUarqdpaufX7JMMSixX/cdlS5i5i0=
${NIX_CONFIG:-}"

upload=
if [ -n "${HYPERSPOOL_CONNECTION_NIXCACHE_UPLOAD:-}" ]; then
  dir=$(mktemp -d)
  trap 'rm -rf "$dir"' EXIT
  jq -r .value "$HYPERSPOOL_CONNECTION_NIXCACHE_SIGNING_KEY" > "$dir/key"
  jq -r '"machine nixcache.9000.dev login \(.value.username) password \(.value.password)"' \
    "$HYPERSPOOL_CONNECTION_NIXCACHE_UPLOAD" > "$dir/netrc"
  # ncps takes uploads under /upload, and skips paths it already has.
  upload="$cache/upload?secret-key=$dir/key&compression=zstd"
  # Nix runs this after each build, with the new paths in OUT_PATHS. A failed
  # upload mustn't fail the build; the copy at the end tries again.
  cat > "$dir/upload" <<HOOK
#!/usr/bin/env bash
$(command -v nix) copy --option netrc-file "$dir/netrc" --to "$upload" \$OUT_PATHS ||
  echo "upload of \$OUT_PATHS failed, retried at the end" >&2
HOOK
  chmod +x "$dir/upload"
  NIX_CONFIG="$NIX_CONFIG
post-build-hook = $dir/upload"
fi

drvs=() paths=()
total=0
while read -r attr path drv; do
  total=$((total + 1))
  hash=$(basename "$path" | cut -d- -f1)
  if ! curl -fso /dev/null "$cache/$hash.narinfo"; then
    echo "to build: $attr"
    drvs+=("$drv") paths+=("$path")
  fi
done < <(nix eval --impure --raw --expr \
  "import $PWD/.hyperspool/ci/wanted.nix \"$system\" (builtins.getFlake \"git+file://$PWD\")")
echo "${#drvs[@]} of $total outputs aren't in the cache"

# --keep-going, and the failure held until after the upload: one package that
# fails mustn't keep the others out of the cache. Given derivations, nix build
# doesn't hold the hosts' evaluation, 7 GB, in memory while they build.
status=0
if ((${#drvs[@]})); then
  nix build --no-link --keep-going --log-format raw-with-logs --option log-lines 200 "${drvs[@]}" ||
    status=$?
fi

if [ -n "$upload" ]; then
  nix flake archive --option netrc-file "$dir/netrc" --to "$upload"
  built=()
  for p in "${paths[@]}"; do
    if [ -e "$p" ]; then built+=("$p"); fi
  done
  echo "uploading ${#built[@]} outputs and their closures"
  if ((${#built[@]})); then
    nix copy --option netrc-file "$dir/netrc" --to "$upload" "${built[@]}"
  fi
fi
exit "$status"
