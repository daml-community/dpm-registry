# The NOTICES file of the component for one platform: the license notices of
# the third-party code in its dpm-registry executable.
#
# The Haskell packages come from the build plan of the cross-compiled project,
# starting at exe:dpm-registry and following the libraries it links, so the
# list follows the dependencies of each platform. Their license texts come
# from their sources: the Hackage tarballs, and the GHC source for the
# packages that come with GHC.
#
# The C code, which the build plan does not describe, is in c-code.nix. The
# build fails when c-code.nix is out of date: see notices.py.
{
  pkgs,
  project,
  platform,
  # Where the source of this build is, for the LGPL libraries: { url; revision; }.
  source,
}:

let
  lib = pkgs.lib;

  # fromJSON refuses strings that refer to store paths. The plan does not
  # need its context: the build reads the packages' sources, not the plan.
  plan = builtins.fromJSON (
    builtins.unsafeDiscardStringContext (builtins.readFile "${project.plan-nix}/plan.json")
  );
  units = lib.listToAttrs (map (unit: lib.nameValuePair unit.id unit) plan."install-plan");

  # A unit of a package with a custom Setup lists its dependencies by
  # component.
  dependsOf =
    unit:
    unit.depends or (lib.concatMap (component: component.depends or [ ]) (
      lib.attrValues (unit.components or { })
    ));

  exe = lib.findFirst (
    unit: unit."pkg-name" == "dpm-registry" && (unit."component-name" or null) == "exe:dpm-registry"
  ) (throw "notices: the build plan has no exe:dpm-registry") plan."install-plan";

  closure = map (entry: units.${entry.key}) (
    builtins.genericClosure {
      startSet = [ { key = exe.id; } ];
      operator = entry: map (id: { key = id; }) (dependsOf units.${entry.key});
    }
  );

  # Our own packages are under LICENSE.
  thirdParty = lib.filter (unit: (unit.style or null) != "local") closure;

  packageNames = lib.unique (map (unit: unit."pkg-name") thirdParty);
  unitOf = name: lib.findFirst (unit: unit."pkg-name" == name) null thirdParty;

  packages = map (
    name:
    let
      unit = unitOf name;
    in
    {
      inherit name;
      version = unit."pkg-version";
      # The packages that come with GHC have no source of their own.
      src = if unit.type == "pre-existing" then null else project.hsPkgs.${name}.src;
    }
  ) packageNames;

  # The nixpkgs packages of the C libraries that the Haskell packages from
  # Hackage link, from their extra-libraries and pkgconfig-depends. Windows
  # system libraries are null. notices.py reads the C libraries of the
  # packages that come with GHC from GHC's package database.
  linkedLibraries = lib.unique (
    lib.concatMap (
      name:
      let
        unit = unitOf name;
        library = project.hsPkgs.${name}.components.library or null;
        libs = lib.flatten [
          (library.config.libs or [ ])
          (library.config.pkgconfig or [ ])
        ];
      in
      lib.optionals (unit.type != "pre-existing" && library != null) (
        map (drv: drv.pname or (lib.getName drv)) (lib.filter (drv: drv != null) libs)
      )
    ) packageNames
  );

  ghc = project.pkg-set.config.ghc.package;

  cCode = import ./c-code.nix {
    inherit lib platform;
    hostPkgs = project.pkgs;
  };

  manifest = pkgs.writeText "dpm-registry-notices-${platform}.json" (
    builtins.toJSON {
      inherit
        platform
        packages
        linkedLibraries
        source
        ;
      inherit (cCode) libraries bundledC systemLibraries;
      ghcSrc = ghc.src;
      ghcVersion = ghc.version;
      # The package database of GHC has the extra-libraries of the packages
      # that come with GHC, such as rts and ghc-bignum.
      ghc = "${ghc}";
    }
  );
in
pkgs.runCommand "dpm-registry-notices-${platform}" { nativeBuildInputs = [ pkgs.python3 ]; } ''
  python3 ${./notices.py} ${manifest} > $out
''
