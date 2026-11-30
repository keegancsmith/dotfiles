#!/usr/bin/env bash
# Bumps package.nix to the latest amp-desktop in Amp's apt repository.
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

index=$(curl -fsSL https://static.ampcode.com/linux/dists/stable/main/binary-amd64/Packages)

# The index may list several versions; pick the highest.
version=$(awk '/^Package: /{p=$2} p=="amp-desktop" && /^Version: /{print $2}' <<<"$index" | sort -V | tail -n1)
sha256=$(awk -v want="$version" '/^Package: /{p=$2} /^Version: /{v=$2} p=="amp-desktop" && v==want && /^SHA256: /{print $2}' <<<"$index")

current=$(sed -n 's/^  version = "\(.*\)";/\1/p' package.nix)
if [[ "$version" == "$current" ]]; then
  echo "amp-desktop is up to date at $version"
  exit 0
fi

hash=$(nix hash convert --hash-algo sha256 --to sri "$sha256")
sed -i \
  -e "s|^  version = \".*\";|  version = \"$version\";|" \
  -e "s|^    hash = \".*\";|    hash = \"$hash\";|" \
  package.nix
echo "amp-desktop: $current -> $version"
