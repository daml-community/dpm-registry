root=$(zot_root)
instance=$(zot_instance_name "$root")
zot_require_unit "$(zot_unit_file "$instance")"
if [ "$#" -eq 0 ]; then
  exec journalctl --user -u "$instance.service" -f
fi
exec journalctl --user -u "$instance.service" "$@"
