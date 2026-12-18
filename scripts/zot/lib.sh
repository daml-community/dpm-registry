# Functions for the zot-* commands, registry-server-up and the dev shell hook.

zot_quadlet_directory() {
  # The user directory that podman's quadlet generator reads. The generator also
  # reads $XDG_RUNTIME_DIR/containers/systemd and directories under /etc, but
  # $XDG_RUNTIME_DIR does not persist across reboots and /etc needs root.
  printf '%s\n' "${XDG_CONFIG_HOME:-$HOME/.config}/containers/systemd"
}

# Print REGISTRY_CHECKOUT, or else $PWD or its closest parent directory that
# has registry-component/dpm-registry.cabal. realpath resolves symbolic links,
# so a symlinked path and its target give the same instance name and port.
#
# A caller that sets REGISTRY_CHECKOUT gets that directory without the check
# for dpm-registry.cabal, because a demo in its own repository runs these
# commands for a zot instance of its own and doesn't have a copy of the
# plugin's source.
zot_root() {
  if [ -n "${REGISTRY_CHECKOUT:-}" ]; then
    realpath "$REGISTRY_CHECKOUT"
    return
  fi
  local dir=$PWD
  while [ ! -f "$dir/registry-component/dpm-registry.cabal" ] && [ "$dir" != / ]; do
    dir=$(dirname "$dir")
  done
  if [ ! -f "$dir/registry-component/dpm-registry.cabal" ]; then
    printf 'zot: %s is not a checkout of dpm-registry\n  run the command in the checkout, or set REGISTRY_CHECKOUT to the checkout\n' "$PWD" >&2
    return 1
  fi
  realpath "$dir"
}

zot_hash8() {
  printf '%s' "$1" | sha256sum | cut -c1-8
}

# The hash of the path distinguishes checkouts that have the same directory
# name, for example two clones of one repository.
zot_instance_name() {
  local slug=${1##*/}
  printf 'zot-%s-%s\n' "${slug//[^a-zA-Z0-9_-]/-}" "$(zot_hash8 "$1")"
}

zot_unit_file() {
  printf '%s/%s.container\n' "$(zot_quadlet_directory)" "$1"
}

zot_port_is_open() {
  (exec 3<>"/dev/tcp/$1/$2") 2>/dev/null
}

zot_wait_for_http() {
  local url=$1
  local service=$2
  local timeout=$3
  local deadline=$(( SECONDS + timeout ))

  # -fs, not -fsS: requests fail while the service starts, so do not print the
  # errors.
  until curl -fs -o /dev/null "$url"; do
    if ! systemctl --user is-active --quiet "$service"; then
      echo "zot: $service failed to start" >&2
      systemctl --user status --no-pager --lines=20 "$service" >&2 || true
      return 1
    fi
    if [ "$SECONDS" -ge "$deadline" ]; then
      echo "zot: $service did not answer on $url within ${timeout}s" >&2
      echo "zot: inspect with: journalctl --user -u $service -n 50" >&2
      return 1
    fi
    sleep 0.3
  done
}

# Derive the port from a hash of the path, so a checkout gets the same port on
# each start. zot-up writes the port to .zot/port, so a port chosen after a
# collision stays.
zot_port() {
  local root=$1
  local file=$root/.zot/port
  local hash base port

  if [ -r "$file" ]; then
    cat "$file"
    return 0
  fi

  hash=$(zot_hash8 "$root")
  base=$(( 20000 + 0x$hash % 10000 ))
  port=$base
  # A port is in use when a connection to it succeeds.
  while [ "$port" -lt 30000 ] && zot_port_is_open 127.0.0.1 "$port"; do
    port=$(( port + 1 ))
  done

  if [ "$port" -ge 30000 ]; then
    echo "zot: no free port in 20000-29999" >&2
    return 1
  fi

  printf '%s\n' "$port"
}

zot_require_unit() {
  local unit=$1
  if [ ! -f "$unit" ]; then
    echo "zot: no instance configured for this checkout; run zot-up first" >&2
    return 1
  fi
}
