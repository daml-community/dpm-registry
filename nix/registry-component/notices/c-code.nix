# The C code in the dpm-registry executable that the build plan does not
# describe. notices.py fails the build, and names the entry to add, when a
# Haskell package with C code is not in bundledC at its version, or when a
# Haskell package links a C library that is not in libraries.
{
  lib,
  hostPkgs,
  platform,
}:

let
  isWindows = lib.hasPrefix "windows-" platform;
  libc = hostPkgs.stdenv.cc.libc;
in
{
  # C libraries, by the name of their nixpkgs package. The version and the
  # license files come from the package that the build links. A library is in
  # NOTICES when:
  #   alwaysLinked: the C compiler links it into every executable (the libc);
  #   linkNames: a linked package of GHC, such as rts or ghc-bignum, has one
  #     of these names in its extra-libraries;
  #   or a Haskell package links the nixpkgs package of this name.
  # lgpl: NOTICES tells how to relink the executable with a modified version
  # of the library, which the LGPL requires of static linking.
  libraries = {
    # The runtime system calls C functions through libffi.
    libffi = {
      inherit (hostPkgs.libffi) version src;
      license = "MIT";
      url = "https://sourceware.org/libffi/";
      licenseFiles = [ "LICENSE" ];
      linkNames = [ "ffi" ];
    };

    # ghc-bignum implements Integer with GMP, except on Windows: see
    # windowsCompiler in ../default.nix.
    gmp = {
      inherit (hostPkgs.gmp) version src;
      license = "LGPL-3.0-or-later OR GPL-2.0-or-later";
      url = "https://gmplib.org";
      licenseFiles = [
        "COPYING.LESSERv3"
        "COPYINGv3"
        "COPYINGv2"
      ];
      linkNames = [ "gmp" ];
      lgpl = true;
    };

    # The runtime system of Linux uses libnuma for +RTS --numa.
    numactl = {
      inherit (hostPkgs.numactl) version src;
      license = "LGPL-2.1-only";
      url = "https://github.com/numactl/numactl";
      licenseFiles = [ "LICENSE.LGPL2.1" ];
      linkNames = [ "numa" ];
      lgpl = true;
    };

    zlib = {
      inherit (hostPkgs.zlib) version src;
      license = "Zlib";
      url = "https://zlib.net";
      licenseFiles = [ "LICENSE" ];
    };
  }
  // lib.optionalAttrs (!isWindows) {
    # The Linux executables link musl statically.
    musl = {
      inherit (libc) version src;
      license = "MIT";
      url = "https://musl.libc.org";
      licenseFiles = [ "COPYRIGHT" ];
      alwaysLinked = true;
    };
  }
  // lib.optionalAttrs isWindows {
    # The Windows executables link the mingw-w64 runtime statically. Its
    # project lists the notices that binaries must include in one file.
    mingw-w64 = {
      inherit (libc) version src;
      license = "ZPL-2.1 and others";
      url = "https://www.mingw-w64.org";
      licenseFiles = [ "COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt" ];
      alwaysLinked = true;
      # The static archives of the runtime that the runtime system links.
      linkNames = [
        "mingw32"
        "mingwex"
        "m"
      ];
    };
    # winpthreads, which the runtime system links.
    mingw_w64-pthreads = {
      inherit (hostPkgs.windows.pthreads) version src;
      license = "MIT AND BSD-3-Clause";
      url = "https://www.mingw-w64.org";
      licenseFiles = [ "mingw-w64-libraries/winpthreads/COPYING" ];
      linkNames = [ "pthread" ];
    };
  };

  # Link names in the extra-libraries of GHC's packages that need no entry:
  # parts of the libc, which is in libraries, and the import libraries of
  # Windows DLLs, which the executable loads from Windows.
  systemLibraries =
    if isWindows then
      [
        "advapi32"
        "dbghelp"
        "gdi32"
        "imm32"
        "kernel32"
        "msimg32"
        "ntdll"
        "ole32"
        "psapi"
        "rpcrt4"
        "shell32"
        "shfolder"
        "shlwapi"
        "ucrt"
        "user32"
        "winmm"
        "ws2_32"
        "wsock32"
      ]
    else
      [
        "c"
        "m"
        "rt"
        "dl"
        "pthread"
      ];

  # Haskell packages that compile C code, reviewed at this version. The
  # package's own license files are in NOTICES anyway. An entry adds the
  # notices of the third-party C code in the package:
  #   licenseFiles: further license files in the package source.
  #   collectSourceNotices: the distinct license comments of its C files.
  #   texts: license texts that the C files refer to but do not contain.
  # An empty entry records that the C code is the package authors' own.
  bundledC = {
    # Packages that come with GHC.
    "binary-0.8.9.3" = { };
    # fpstring.c and is-valid-utf8.c name their own copyright holders.
    "bytestring-0.12.2.0" = {
      collectSourceNotices = true;
    };
    # md5.c is in the public domain.
    "ghc-internal-9.1401.0" = { };
    "process-1.6.26.1" = { };
    # The runtime system contains xxHash, and the ELF relocation tables of
    # LLVM in its linker.
    "rts-1.0.3" = {
      licenseFiles = [ "linker/ELFRelocs/LICENSE-LLVM.TXT" ];
      collectSourceNotices = true;
    };
    "text-2.1.3" = { };
    "time-1.15" = { };
    "unix-2.8.8.0" = { };
    # dumpBMP.c is sample code of Microsoft, with a copyright notice.
    "Win32-2.14.2.1" = {
      collectSourceNotices = true;
    };

    # Packages from Hackage.
    "ansi-terminal-1.1.5" = { };
    "bitvec-1.1.6.0" = { };
    # crypton contains code of the Android Open Source Project, Google,
    # Cryptography Research (decaf, MIT), and BLAKE2 and Argon2 (CC0 or
    # Apache-2.0), among others. The decaf files refer to an MIT license file
    # that the package does not contain.
    "crypton-1.1.4" = {
      collectSourceNotices = true;
      texts = [
        {
          title = "The MIT License, which the files in cbits/decaf refer to:";
          file = ./mit.txt;
        }
      ];
    };
    # digest contains Google's crc32c.
    "digest-0.0.2.1" = {
      licenseFiles = [ "external/crc32c/LICENSE" ];
    };
    "half-0.3.3" = { };
    # hashable contains xxHash.
    "hashable-1.5.1.0" = {
      collectSourceNotices = true;
    };
    "libyaml-0.1.4" = { };
    # libyaml-clib contains libyaml.
    "libyaml-clib-0.2.5" = {
      licenseFiles = [ "cbits/License" ];
    };
    # Windows uses network < 3.2.8: see cabal.project.
    "network-3.2.7.0" = { };
    "network-3.2.8.0" = { };
    "primitive-0.9.1.0" = { };
    "splitmix-0.1.3.2" = { };
    # text-helper.c contains Björn Höhrmann's UTF-8 decoder.
    "streaming-commons-0.2.3.1" = {
      collectSourceNotices = true;
    };
    "text-short-0.1.6.1" = { };
    "time-hourglass-0.3.0" = { };
    "unix-compat-0.7.4.1" = { };
    # strftime.c and strptime.c come from FreeBSD.
    "unix-time-0.5.0" = {
      collectSourceNotices = true;
    };
    "unliftio-0.2.25.1" = { };
    "zlib-0.7.1.1" = { };
  };
}
