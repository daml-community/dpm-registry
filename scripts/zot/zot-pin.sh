# Resolve `repo` and `tag` of nix/zot/image.nix to a manifest digest and write
# the digest to nix/zot/image-digest, so that the image reference does not
# change when the tag is moved to another image.
root=$(zot_root)
image=$root/nix/zot/image.nix
repository=$(nix eval --raw --file "$image" repo)
tag=$(nix eval --raw --file "$image" tag)

manifest=$(mktemp)
trap 'rm -f "$manifest"' EXIT

echo "zot-pin: resolving docker://$repository:$tag"
skopeo inspect --raw "docker://$repository:$tag" >"$manifest"

# skopeo manifest-digest hashes the raw manifest bytes, which for a
# multi-architecture tag are the bytes of the index. `skopeo inspect` without
# --raw describes the manifest of one architecture instead.
digest=$(skopeo manifest-digest "$manifest")

printf '%s\n' "$digest" >"$root/nix/zot/image-digest"

printf 'zot-pin: %s:%s -> %s\n' "$repository" "$tag" "$digest"
echo "zot-pin: re-enter the dev shell (direnv reload) to rebuild the zot commands with the new digest, then run zot-up"
