# Pinned upstream zot image.
#
# To update the image, change `tag` and run zot-pin. zot-pin writes the
# tag's digest to image-digest.
#
# project-zot's release workflow publishes the image as a multi-architecture
# manifest index, so `digest` covers every architecture, and podman selects the
# image for the host's architecture.
{
  repo = "ghcr.io/project-zot/zot";
  tag = "v2.1.21";

  digest = builtins.replaceStrings [ "\n" ] [ "" ] (builtins.readFile ./image-digest);
}
