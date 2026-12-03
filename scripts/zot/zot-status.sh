root=$(zot_root)
instance=$(zot_instance_name "$root")
state=$root/.zot
unit=$(zot_unit_file "$instance")
zot_require_unit "$unit"

port=$(zot_port "$root")

printf 'instance  %s\n' "$instance"
printf 'checkout  %s\n' "$root"
printf 'registry  127.0.0.1:%s\n' "$port"
printf 'unit      %s\n' "$unit"
printf 'image     %s\n' "$ZOT_IMAGE_REF"
printf 'active    %s\n' "$(systemctl --user is-active "$instance.service" 2>/dev/null || true)"
printf 'config    %s\n' "$(readlink -f "$state/config" 2>/dev/null || echo -)"

printf 'storage   %s' "$state/storage"
if [ -d "$state/storage" ]; then
  printf ' (%s)' "$(du -sh "$state/storage" | cut -f1)"
fi
printf '\n'

if catalog=$(curl -fs "http://127.0.0.1:$port/v2/_catalog"); then
  printf 'catalog   %s\n' "$(printf '%s' "$catalog" | jq -c '.repositories')"
else
  printf 'catalog   unreachable\n'
fi
