#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

REGISTRY="${FHIR_PACKAGE_REGISTRY:-https://packages.fhir.org}"
STORE="${FHIR_PACKAGE_STORE:-$HOME/.fhir/packages}"
LINK_DIR="${FHIR_PACKAGE_LINK_DIR:-}"

[ $# -gt 0 ] || { echo "usage: $(basename "$0") <name@version> ..." >&2; exit 1; }

mkdir -p "$STORE"
[ -z "$LINK_DIR" ] || mkdir -p "$LINK_DIR"

link_package() {
  [ -n "$LINK_DIR" ] || return 0
  ln -sfn "$1" "$LINK_DIR/$2"
  echo "linked $LINK_DIR/$2"
}

for ref in "$@"; do
  name="${ref%@*}"
  version="${ref##*@}"
  if [ "$name" = "$version" ]; then
    echo "expected <name>@<version>, got '$ref'" >&2
    exit 1
  fi
  target="$STORE/$name#$version"

  if [ -d "$target" ]; then
    echo "have $name#$version"
    link_package "$target" "$name#$version"
    continue
  fi

  work="$(mktemp -d)"
  trap 'rm -rf "$work"' EXIT
  echo "fetching $name@$version from $REGISTRY"
  # -f so a 404 is a failure rather than an HTML page written to disk
  curl -sSLf --netrc-optional -o "$work/package.tgz" "$REGISTRY/$name/$version"

  # Is it a tarball at all? A registry may answer 200 with JSON
  # metadata at this path.
  if [ "$(head -c 2 "$work/package.tgz" | od -An -tx1 | tr -d ' ')" != "1f8b" ]; then
    echo "$REGISTRY/$name/$version did not serve a gzip tarball." >&2
    echo "First bytes: $(head -c 60 "$work/package.tgz" | tr -d '\0')" >&2
    echo "(FHIR_PACKAGE_REGISTRY must speak the FHIR package registry" >&2
    echo " dialect -- <name>/<version> returning a tarball, as" >&2
    echo " packages.fhir.org does. An npm registry does not.)" >&2
    exit 1
  fi

  mkdir -p "$work/x"
  tar xzf "$work/package.tgz" -C "$work/x"

  # A FHIR package tarball has everything under package/.
  [ -d "$work/x/package" ] || {
    echo "$name@$version is not a FHIR package tarball (no package/)" >&2
    exit 1
  }

  # And it has to be the package that was asked for: npmjs.com serves
  # placeholder packages under several FHIR package names.
  # Read as JSON: "name" also occurs inside "maintainers".
  read -r got_name got_version < <(python3 -c '
import json, sys
meta = json.load(open(sys.argv[1]))
print(meta.get("name"), meta.get("version"))' "$work/x/package/package.json")
  if [ "$got_name" != "$name" ] || [ "$got_version" != "$version" ]; then
    echo "$REGISTRY served '$got_name@$got_version' for '$name@$version'" >&2
    echo "(a registry proxying npmjs will do this: several FHIR" >&2
    echo " package names there are security-holder stubs)" >&2
    exit 1
  fi
  # Into place in one move, so an interrupted fetch leaves nothing
  # half-extracted.
  mv "$work/x/package" "$target.partial"
  mv "$target.partial" "$target"
  rm -rf "$work"
  trap - EXIT
  echo "installed $target"
  link_package "$target" "$name#$version"
done
