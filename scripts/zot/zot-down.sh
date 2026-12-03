root=$(zot_root)
instance=$(zot_instance_name "$root")
zot_require_unit "$(zot_unit_file "$instance")"
systemctl --user stop "$instance.service"
printf 'zot: %s stopped\n' "$instance"
