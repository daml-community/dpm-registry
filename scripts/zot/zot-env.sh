# Print export statements for this checkout's instance, which the dev shell
# hook evaluates. zot-env reads .zot/port but does not create .zot, so entering
# the dev shell does not add files to the checkout.
root=$(zot_root)
port=$(zot_port "$root")

printf 'export ZOT_PORT=%s\n' "$port"
printf 'export ZOT_REGISTRY=127.0.0.1:%s\n' "$port"
