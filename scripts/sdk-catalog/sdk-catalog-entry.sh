# Writes the SDK catalog entry of a damlc into registry-server/sdk-catalog.json.
#
# The registry server refuses an upload that holds an SDK package its catalog
# does not list. A damlc compiles daml-prim and daml-stdlib for the Daml-LF
# target of the build, so their package ids differ between targets, and an entry
# has to list the SDK packages of every target the damlc accepts. This builds a
# package with only SDK dependencies at each of those targets and reads the ids
# of the other packages in its DAR.
#
# daml-script is the only component of the SDK that exports DARs, so it is the
# only one whose packages end up in the DAR of a package that uses it.
#
# Usage: sdk-catalog-entry <damlc component directory>
#                          [daml-script component directory] [catalog file]

set -euo pipefail

component=${1:?pass the damlc component, the directory that holds component.yaml and damlc-dist-dpm}
component=$(realpath "$component")
if [ -f "$component" ]; then
  component=$(dirname "$(dirname "$component")")
fi
damlc=$component/damlc-dist-dpm/damlc
if [ ! -f "$component/component.yaml" ] || [ ! -x "$damlc" ]; then
  printf '%s does not have a component.yaml and damlc-dist-dpm/damlc\n' "$component" >&2
  exit 2
fi

script_component=${2:-}
if [ -n "$script_component" ]; then
  script_component=$(realpath "$script_component")
  if [ ! -f "$script_component/component.yaml" ]; then
    printf '%s does not have a component.yaml\n' "$script_component" >&2
    exit 2
  fi
fi

root=${REGISTRY_CHECKOUT:-$(git rev-parse --show-toplevel 2>/dev/null || printf '%s' "$PWD")}
catalog=${3:-$root/registry-server/sdk-catalog.json}
if [ ! -f "$catalog" ]; then
  printf '%s does not exist\n' "$catalog" >&2
  exit 2
fi

# dpm finds a component by the name of its directory in the cache, and the DAR
# records the version that damlc reports, so the symlink is named after that
# version.
version=$("$damlc" --help 2>/dev/null | sed -n 's/.*SDK Version: *//p')
if [ -z "$version" ]; then
  printf '%s does not report an SDK version\n' "$damlc" >&2
  exit 2
fi
installed=${DPM_HOME:-$HOME/.dpm}/cache/components/damlc/$version
mkdir -p "$(dirname "$installed")"
ln -sfn "$component" "$installed"
if [ -n "$script_component" ]; then
  installed_script=${DPM_HOME:-$HOME/.dpm}/cache/components/daml-script/$version
  mkdir -p "$(dirname "$installed_script")"
  ln -sfn "$script_component" "$installed_script"
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/daml"
cat > "$work/daml/SdkDependencies.daml" <<'DAML'
module SdkDependencies where

unusedValue : Int
unusedValue = 1
DAML
if [ -n "$script_component" ]; then
  cat >> "$work/daml/SdkDependencies.daml" <<'DAML'

unusedScript : Script ()
unusedScript = pure ()
DAML
  # The import has to come before the definitions, so sed inserts it after the
  # module header.
  sed -i '1a\
import Daml.Script' "$work/daml/SdkDependencies.daml"
fi

write_project() {
  cat > "$work/daml.yaml" <<PROJECT
components:
  - damlc:$version
PROJECT
  if [ -n "$script_component" ]; then
    printf '  - daml-script:%s\n' "$version" >> "$work/daml.yaml"
  fi
  cat >> "$work/daml.yaml" <<PROJECT
name: sdk-dependencies
version: 1.0.0
source: daml
dependencies:
  - daml-prim
  - daml-stdlib
PROJECT
  if [ -n "$script_component" ]; then
    printf '  - daml-script\n' >> "$work/daml.yaml"
  fi
  cat >> "$work/daml.yaml" <<PROJECT
build-options:
  - --target=$1
PROJECT
}

# damlc lists the targets it accepts when it is given one it does not know.
# The catalog keys its package lists by Daml-LF version, which is a major
# number with either a minor number or dev, so a staging target such as
# 2.5-staging doesn't have a key and is left out.
write_project 0.0
accepted=$( (cd "$work" && dpm build 2>&1 || true) |
  sed -n 's/.*accepted versions: \[\(.*\)\].*/\1/p' |
  tr -d '"' | tr ',' '\n' || true)
targets=$(printf '%s\n' "$accepted" | grep -E '^[0-9]+\.([0-9]+|dev)$' || true)
skipped=$(printf '%s\n' "$accepted" | grep -vE '^[0-9]+\.([0-9]+|dev)$' | grep -E '\S' || true)
if [ -z "$targets" ]; then
  printf '%s did not report which Daml-LF targets it accepts\n' "$damlc" >&2
  exit 1
fi

printf 'damlc %s compiles to the targets %s\n' "$version" "$(printf '%s' "$targets" | tr '\n' ' ')"
if [ -n "$skipped" ]; then
  printf 'the entry leaves out %s, which are not Daml-LF versions that the catalog can key by\n' "$(printf '%s' "$skipped" | tr '\n' ' ')"
fi

: > "$work/by-target.json"
for target in $targets; do
  write_project "$target"
  rm -rf "$work/.daml"
  (cd "$work" && dpm build >/dev/null)
  dar=$(find "$work/.daml/dist" -name '*.dar' | head -1)
  (cd "$work" && dpm damlc inspect-dar --json "$dar") |
    jq --arg target "$target" '
      .main_package_id as $main
      | { ($target): [ .packages | to_entries[] | select(.key != $main)
                       | {"package-id": .key, "package-name": .value.name, "package-version": .value.version}
                       | . ] }' \
    >> "$work/by-target.json"
done

# Keep the manifest SDK versions of an entry that is already there: a damlc can
# write a DAR manifest with another version than its own, and the script can't
# tell which, so the operator sets them by hand.
extra_components=$(if [ -n "$script_component" ]; then jq -n --arg v "$version" '{"daml-script": $v}'; else printf '{}'; fi)
jq --arg v "$version" --argjson extraComponents "$extra_components" --slurpfile sets "$work/by-target.json" '
  (.[$v]["manifest-sdk-versions"] // [$v]) as $manifestVersions
  | . + { ($v): {
        "manifest-sdk-versions": $manifestVersions,
        "components": ((.[$v].components // {}) + {"damlc": $v} + $extraComponents),
        "packages-by-lf-version": ($sets | add)
      } }' "$catalog" > "$catalog.new"
mv "$catalog.new" "$catalog"
jq -r --arg v "$version" '
  .[$v]["packages-by-lf-version"] | to_entries[] | "  \(.key): \(.value | length) SDK packages"
' "$catalog"
printf 'wrote the entry of %s to %s\n' "$version" "$catalog"
