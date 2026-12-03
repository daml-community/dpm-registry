autostart=0
while [ "$#" -gt 0 ]; do
  case $1 in
    --autostart)
      autostart=1
      ;;
    -h | --help)
      cat <<'USAGE'
usage: zot-up [--autostart]

Starts this checkout's zot registry, creating or updating its quadlet unit
first. Safe to re-run: it re-renders the unit and restarts into the current
configuration.

  --autostart  also start the instance at login
USAGE
      exit 0
      ;;
    *)
      echo "zot-up: unknown argument: $1" >&2
      exit 2
      ;;
  esac
  shift
done

root=$(zot_root)
instance=$(zot_instance_name "$root")
state=$root/.zot
quadlet_directory=$(zot_quadlet_directory)
unit=$(zot_unit_file "$instance")

mkdir -p "$state/storage" "$quadlet_directory"

port=$(zot_port "$root")
printf '%s\n' "$port" >"$state/port"

# Link .zot/config to the store path of the config that this instance runs
# with. Nix builds the config from nix/zot/config.nix.
ln -sfn "$ZOT_CONFIG_PATH" "$state/config"

# Pull the image here instead of in the .image unit, so that the user sees the
# progress and a slow first pull does not exceed systemd's start timeout.
if ! podman image exists "$ZOT_IMAGE_REF"; then
  echo "zot: pulling $ZOT_IMAGE_REF"
  podman pull "$ZOT_IMAGE_REF"
fi

install -m 0644 "$ZOT_IMAGE_UNIT_FILE" "$quadlet_directory/$ZOT_IMAGE_UNIT_NAME"

sed \
  -e "s|@ROOT@|$root|g" \
  -e "s|@ID@|$instance|g" \
  -e "s|@PORT@|$port|g" \
  -e "s|@CONFIG@|$ZOT_CONFIG_PATH|g" \
  "$ZOT_CONTAINER_UNIT_TEMPLATE" >"$unit.tmp"

if [ "$autostart" -eq 1 ]; then
  printf '\n[Install]\nWantedBy=default.target\n' >>"$unit.tmp"
fi

chmod 0644 "$unit.tmp"
mv "$unit.tmp" "$unit"

systemctl --user daemon-reload
systemctl --user restart "$instance.service"

zot_wait_for_http "http://127.0.0.1:$port/v2/" "$instance.service" 30

if [ "$(loginctl show-user "$(id -un)" --property=Linger --value 2>/dev/null || echo no)" != "yes" ]; then
  echo "zot: note: lingering is off, so this instance stops when your last session ends."
  echo "zot:       to keep it running: loginctl enable-linger $(id -un)"
fi

printf 'zot: %s ready\n' "$instance"
printf 'zot:   registry  127.0.0.1:%s\n' "$port"
printf 'zot:   storage   %s\n' "$state/storage"
printf 'zot:   config    %s\n' "$ZOT_CONFIG_PATH"
printf 'zot:   logs      journalctl --user -u %s -f\n' "$instance"
