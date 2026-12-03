# zot server configuration. nix/zot/default.nix writes it to the store as JSON.
#
# Each checkout evaluates its own copy of this file, so two checkouts can run
# the same zot image with different settings. A change gives a new store path:
# re-enter the dev shell and run zot-up, which writes the new path into the
# unit and restarts the instance.
#
# All paths are paths in the container.
let
  # Pull-through mirror of Digital Asset's public registry. zot fetches a
  # manifest or blob from upstream when a client first requests it, and then
  # serves it from local storage.
  #
  # zot answers `GET /v2/<repository>/tags/list` from local storage, so
  # `dpm versions --all` and `dpm tags` list only the versions that clients
  # have fetched through this mirror, not all versions upstream, and they do
  # not report an error. A request for a version by its tag makes zot sync that
  # version.
  #
  # When a request makes zot sync a large artifact that it does not have yet,
  # the connection of that request can close while the sync continues in the
  # background. A retry after the sync gets the artifact from local storage.
  upstreamMirror = {
    registries = [
      {
        urls = [ "https://europe-docker.pkg.dev" ];
        onDemand = true;
        maxRetries = 2;
        retryDelay = "5s";

        # dpm uses `<host>/da-images/public` as its registry (DPM_REGISTRY in
        # nix/dpm/default.nix), so the repository paths that dpm requests are
        # the upstream paths, and zot does not have to rewrite them.
        content = [ { prefix = "/da-images/public/**"; } ];
      }
    ];
  };
in

{
  # zot logs a warning at startup when this is not the version of the OCI
  # distribution specification that it implements.
  distSpecVersion = "1.1.1";

  storage = {
    # The path that the default config of the upstream image uses. The quadlet
    # unit mounts <checkout>/.zot/storage here.
    rootDirectory = "/var/lib/registry";
  };

  http = {
    # Listen on all interfaces of the container, so that zot accepts the
    # connections that podman forwards from the published port. PublishPort in
    # the quadlet unit binds only 127.0.0.1 on the host.
    address = "0.0.0.0";
    port = "5000";

    # Accept Docker manifest v2 schema 2 as well as OCI, which is what
    # `podman push` may send. Upstream's default config sets this too.
    compat = [ "docker2s2" ];
  };

  log = {
    # Without `output`, zot logs to stdout, so the logs go to the journal.
    level = "info";
  };

  extensions = {
    # GraphQL at /v2/_zot/ext/search.
    #
    # Do not add a `cve` key: it enables trivy CVE scanning, which downloads a
    # database of several hundred megabytes at startup. The config file in the
    # upstream image enables it, and this configuration replaces that file
    # mainly to disable the scan.
    search.enable = true;
    ui.enable = true;
    sync = upstreamMirror;
  };

  # `http.auth` and `http.accessControl` are not set, so anyone who can connect
  # can read and write every repository. The registry is for local development,
  # and the host publishes it only on the loopback interface.
}
