quadlet_directory=$(zot_quadlet_directory)
shopt -s nullglob
units=("$quadlet_directory"/zot-*.container)

if [ "${#units[@]}" -eq 0 ]; then
  echo "no zot instances configured"
  exit 0
fi

printf '%-30s %-6s %-9s %s\n' INSTANCE PORT STATE CHECKOUT
for unit in "${units[@]}"; do
  instance=$(basename "$unit" .container)
  checkout=$(sed -n 's/^# checkout: //p' "$unit" | head -1)
  port=$(sed -n 's/^PublishPort=127\.0\.0\.1:\([0-9]\{1,\}\):.*/\1/p' "$unit" | head -1)
  active=$(systemctl --user is-active "$instance.service" 2>/dev/null || true)
  [ -n "$active" ] || active=unknown

  note=""
  if [ -n "$checkout" ] && [ ! -d "$checkout" ]; then
    note=" (checkout does not exist; run zot-destroy in a new directory at that path, or rm $unit)"
  fi

  printf '%-30s %-6s %-9s %s%s\n' "$instance" "${port:--}" "$active" "${checkout:--}" "$note"
done
