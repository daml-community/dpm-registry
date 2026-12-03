purge=0
while [ "$#" -gt 0 ]; do
  case $1 in
    --purge)
      purge=1
      ;;
    -h | --help)
      cat <<'USAGE'
usage: zot-destroy [--purge]

Stops this checkout's instance and removes its quadlet unit.

  --purge  also delete .zot/storage, which contains the pushed artifacts, and
           .zot/port and .zot/config
USAGE
      exit 0
      ;;
    *)
      echo "zot-destroy: unknown argument: $1" >&2
      exit 2
      ;;
  esac
  shift
done

root=$(zot_root)
instance=$(zot_instance_name "$root")
state=$root/.zot
unit=$(zot_unit_file "$instance")

systemctl --user stop "$instance.service" 2>/dev/null || true
rm -f "$unit"
systemctl --user daemon-reload
printf 'zot: %s removed\n' "$instance"

# Do not remove the .image unit: other checkouts that use the same image share
# it.

if [ "$purge" -eq 1 ]; then
  rm -rf "$state/storage" "$state/port" "$state/config"
  printf 'zot: purged %s\n' "$state"
fi
