# dpm-registry

A package manager and registry for the Daml ecosystem. Supply chain security and
package (DAR) auditing is backed by the
[`dpm-identity`](https://github.com/daml-community/dpm-identity) project.

## Usage

The package manager is a [`dpm`](https://docs.canton.network/sdks-tools/cli-tools/dpm) *component*.

dpm doesn't run components in a project that sets `sdk-version`, so replace
that line in `daml.yaml` with the matching Daml compiler component:
```yaml
components: [damlc:3.5.2]
```

Then add the package manager to your Daml project:
```bash
dpm add component oci://oci.canton.obsidian.systems/registry:latest
```

This installs the `dpm registry` command.

To start developing your project using the package manager do:
```bash
dpm registry init
dpm registry --help
```

Searching and adding packages:
```bash
dpm registry search <term>
dpm registry add <publisher>/<package> [^1.2.0]
dpm build
```

Verifying a DAR against its audits:
```bash
dpm registry audit <dar>
```

## Development

The project is written in Haskell and uses Nix for development.

Structure:
- `./registry-component`: the `dpm` component.
- `./registry-server`: the server part of the package manager. It hosts the index file used by the component and accepts package publications.
- `./registry-types`: data formats and the HTTP API shared between component and server.
- `./registry-common`: shared code between component and server.

### Building
```sh
nix develop
cabal build all
```

Accept the binary caches from `nixConfig` when Nix asks, or it will build the
[haskell.nix](https://github.com/ican-group/haskell.nix)-provided GHC from
source.

Static builds of the component, on x86_64 Linux:
```sh
nix build .#dpm-registry-component-linux-amd64
nix build .#dpm-registry-component-windows-amd64
```

The build writes `NOTICES` next to `LICENSE`: the license notices of the
third-party code in the executable. It fails when a dependency compiles C code
or links a C library that `nix/registry-component/notices/c-code.nix` does not
list, and names the entry to add. To build only `NOTICES`:
```sh
nix build .#dpm-registry-component-linux-amd64.notices
```

### Testing locally
The registry server and component need an OCI-compatible registry for publishing and downloading DARs and package metadata.
Our setup uses [zot](https://zotregistry.dev/).

zot runs as a podman container under `systemd --user`, so you need podman.

```sh
nix develop
zot-up
REGISTRY_PUBLISHERS=alice \
IDENTITY_REPOSITORY_URL=../dpm-identity \
IDENTITY_REPOSITORY_PUBLIC_URL=../dpm-identity \
registry-server-up
```

The server listens on 127.0.0.1:8080. Logs:
`journalctl --user -u dpm-registry-server -f`.

`registry-server-up` reads these variables:
- `REGISTRY_PUBLISHERS`: the identities that can publish, separated by spaces.
- `IDENTITY_REPOSITORY_URL`: the identity repository the server fetches.
- `IDENTITY_REPOSITORY_PUBLIC_URL`: the URL of that repository in the index.
- `REGISTRY_CATEGORIES`: the allowed categories, separated by commas.

Both URLs default to the
[`dpm-identity`](https://github.com/daml-community/dpm-identity) repository.
The server reads the identity repository at startup, so run
`registry-server-up` again after you change it. To switch to another
repository, delete `.registry-server/identity-repository` first.

To use the component with the local server, push it to zot and add it to a
Daml project:
```sh
registry-component-push <project>
cd <project>
dpm registry init --url http://127.0.0.1:8080
```

Stop everything with `registry-server-down` and `zot-down`. `zot-destroy
--purge` also deletes zot's data.
