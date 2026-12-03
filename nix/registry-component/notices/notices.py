"""Write the NOTICES file of the component to standard output.

The argument is a JSON manifest that notices/default.nix writes: the Haskell
packages that the dpm-registry executable links, the C libraries that it
links, and the reviewed C code of c-code.nix. The script exits with an error
when c-code.nix is out of date or a package has a license outside the
allowlist, so that the component does not build without complete notices.
"""

import json
import os
import re
import sys
import tarfile
import tempfile

ALLOWED_LICENSES = {
    "Apache-2.0",
    "BSD-2-Clause",
    "BSD-3-Clause",
    "ISC",
    "MIT",
    # Requires that recipients learn where the source is. The list at the top
    # of NOTICES gives the source of every package.
    "MPL-2.0",
}

# License names of cabal files that predate SPDX expressions.
LEGACY_LICENSES = {
    "BSD2": "BSD-2-Clause",
    "BSD3": "BSD-3-Clause",
    "Apache-2": "Apache-2.0",
    "MPL-2": "MPL-2.0",
}

C_SOURCE_FIELDS = ("c-sources", "cxx-sources", "asm-sources")
C_SOURCE_SUFFIXES = (".c", ".h", ".cc", ".cpp", ".cxx", ".hpp", ".S", ".s")
LICENSE_FILE_PATTERN = re.compile(r"^(LICEN[CS]E|COPYING|COPYRIGHT)", re.IGNORECASE)
NOTICE_PATTERN = re.compile(r"copyright|licen[cs]e|public domain", re.IGNORECASE)

RULE = "=" * 79
THIN_RULE = "-" * 79

errors = []
scratch = tempfile.mkdtemp()


def unpack(src, label):
    """Return the root directory of a source directory or tarball."""
    if os.path.isdir(src):
        return src
    target = os.path.join(scratch, label)
    os.makedirs(target)
    with tarfile.open(src) as archive:
        archive.extractall(target, filter="data")
    entries = os.listdir(target)
    if len(entries) == 1 and os.path.isdir(os.path.join(target, entries[0])):
        return os.path.join(target, entries[0])
    return target


def cabal_fields(path):
    """Return the values of every field of a cabal file, by lower-case name.

    A field continues on the following lines that are indented more than the
    field. Fields in conditional blocks count, so the result is the union of
    all platforms and flags.
    """
    fields = {}
    current = None
    with open(path, encoding="utf-8", errors="replace") as cabal:
        for line in cabal:
            if line.lstrip().startswith("--") or not line.strip():
                continue
            indent = len(line) - len(line.lstrip())
            match = re.match(r"^(\s*)([A-Za-z][A-Za-z0-9-]*)\s*:(.*)$", line)
            if current is not None and indent > current[1]:
                fields[current[0]][-1] += " " + line.strip()
                continue
            current = None
            if match:
                name = match.group(2).lower()
                fields.setdefault(name, []).append(match.group(3).strip())
                current = (name, indent)
    return fields


def license_ids(expression):
    """Return the license names of an SPDX expression or a legacy name."""
    names = re.findall(r"[A-Za-z0-9.+-]+", expression)
    return [LEGACY_LICENSES.get(n, n) for n in names if n not in ("AND", "OR", "WITH")]


def read_text(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read().strip("\n")


def first_comment(path):
    """Return the first comment of a C file, without the comment markers."""
    text = read_text(path)
    block = re.match(r"\s*/\*(.*?)\*/", text, re.DOTALL)
    if block:
        lines = block.group(1).splitlines()
        lines = [re.sub(r"^\s*\*+ ?", "", l).rstrip() for l in lines]
    else:
        lines = []
        for l in text.splitlines():
            if not l.lstrip().startswith("//"):
                break
            lines.append(re.sub(r"^\s*//+ ?", "", l).rstrip())
    # Drop the doxygen markers and the line breaks that headers spell \n.
    lines = [l.replace(" \\n", "").replace("@copyright", "").rstrip() for l in lines]
    return "\n".join(lines).strip("\n")


LICENSE_TEXT_PATTERN = re.compile(
    r"Redistribution and use|Permission is hereby granted|Permission to use|"
    r"THE SOFTWARE IS PROVIDED|THIS SOFTWARE IS PROVIDED|Licensed under",
    re.IGNORECASE,
)
NOTICE_LINE_PATTERN = re.compile(
    r"copyright|\(c\)|licen[cs]e|public domain|rights reserved|released|"
    r"you may use|^\s*-\s+\S.*:\s*https?://",
    re.IGNORECASE,
)


def notice_of(comment):
    """Return the copyright and license part of a comment.

    A comment with a license text keeps everything from its first copyright
    line on. Other comments keep only their copyright and license lines, and
    not the description of the file.
    """
    lines = comment.splitlines()
    if LICENSE_TEXT_PATTERN.search(comment):
        start = next(
            (i for i, l in enumerate(lines) if re.search(r"copyright|\(c\)", l, re.IGNORECASE)), 0
        )
        lines = lines[start:]
    else:
        lines = [l for l in lines if NOTICE_LINE_PATTERN.search(l)]
    return "\n".join(lines).strip("\n")


def source_notices(root):
    """Return the distinct license notices in the comments of the C files,
    each with the files that have it."""
    notices = {}
    for directory, _, files in sorted(os.walk(root)):
        for name in sorted(files):
            if not name.endswith(C_SOURCE_SUFFIXES):
                continue
            path = os.path.join(directory, name)
            comment = first_comment(path)
            if not (comment and NOTICE_PATTERN.search(comment)):
                continue
            notice = notice_of(comment)
            key = " ".join(notice.split())
            if key:
                notices.setdefault(key, (notice, []))[1].append(os.path.relpath(path, root))
    return list(notices.values())


def package_directory(package, ghc_src):
    if package["src"] is not None:
        return unpack(package["src"], f"{package['name']}-{package['version']}")
    # A package that comes with GHC. Some have a directory of their own name
    # inside their directory, for example containers.
    name = package["name"]
    if name == "rts":
        return os.path.join(ghc_src, "rts")
    for candidate in (
        os.path.join(ghc_src, "libraries", name, name),
        os.path.join(ghc_src, "libraries", name),
    ):
        if os.path.isdir(candidate):
            return candidate
    errors.append(f"{name}: no directory in the GHC source {ghc_src}")
    return None


def describe_package(package, manifest):
    """Return the license and the license texts of a Haskell package."""
    name, version = package["name"], package["version"]
    label = f"{name} {version}"
    root = package_directory(package, manifest["ghcSrc"])
    if root is None:
        return None

    cabal = None
    for candidate in (f"{name}.cabal", f"{name}.cabal.in"):
        if os.path.isfile(os.path.join(root, candidate)):
            cabal = os.path.join(root, candidate)
    if cabal is None:
        errors.append(f"{label}: no {name}.cabal in {root}")
        return None
    fields = cabal_fields(cabal)

    license = (fields.get("license") or [""])[0]
    license = LEGACY_LICENSES.get(license, license)
    unknown = [l for l in license_ids(license) if l not in ALLOWED_LICENSES]
    if not license or unknown:
        errors.append(
            f"{label}: license {license or '(none)'!r} is not on the allowlist of notices.py"
        )

    texts = []
    files = []
    for field in ("license-file", "license-files"):
        for value in fields.get(field, []):
            files += [f for f in re.split(r"[,\s]+", value) if f]
    if not files and name == "rts":
        # The runtime system is under the license of GHC.
        texts.append(read_text(os.path.join(manifest["ghcSrc"], "LICENSE")))
    elif not files:
        files = sorted(f for f in os.listdir(root) if LICENSE_FILE_PATTERN.match(f))
    for file in files:
        path = os.path.join(root, file)
        if os.path.isfile(path):
            texts.append(read_text(path))
        else:
            errors.append(f"{label}: license file {file} is missing")
    if not texts:
        errors.append(f"{label}: no license file")

    # C code: the package must be in bundledC of c-code.nix at this version.
    key = f"{name}-{version}"
    has_c = any(fields.get(f) for f in C_SOURCE_FIELDS)
    reviewed = manifest["bundledC"].get(key)
    extra = []
    if has_c and reviewed is None:
        errors.append(
            f"{label} compiles C code. Review its license notices and add \"{key}\" "
            "to bundledC in nix/registry-component/notices/c-code.nix."
        )
    if reviewed is not None:
        for file in reviewed.get("licenseFiles", []):
            path = os.path.join(root, file)
            if os.path.isfile(path):
                extra.append((f"{file}:", read_text(path)))
            else:
                errors.append(f"{label}: {file} of bundledC is missing")
        if reviewed.get("collectSourceNotices", False):
            for text, files in source_notices(root):
                more = f" and {len(files) - 1} more" if len(files) > 1 else ""
                extra.append((f"notice in {files[0]}{more}:", text))
        for text in reviewed.get("texts", []):
            extra.append((text["title"], read_text(text["file"])))

    if package["src"] is None:
        source = f"included in GHC {manifest['ghcVersion']}, https://gitlab.haskell.org/ghc/ghc"
    else:
        source = f"https://hackage.haskell.org/package/{name}-{version}"
    return {
        "label": label,
        "license": license,
        "source": source,
        "texts": texts,
        "extra": extra,
    }


def ghc_link_names(manifest):
    """Return the C libraries that the linked packages of GHC link: the
    extra-libraries in GHC's package database, by link name."""
    databases = []
    for directory, subdirectories, _ in os.walk(manifest["ghc"]):
        if os.path.basename(directory) == "package.conf.d":
            databases.append(directory)
            subdirectories.clear()
    if len(databases) != 1:
        errors.append(f"GHC {manifest['ghc']} has {len(databases)} package databases, not 1")
        return set()
    names = set()
    for package in manifest["packages"]:
        if package["src"] is not None:
            continue
        prefix = f"{package['name']}-{package['version']}"
        confs = [
            f for f in os.listdir(databases[0])
            if f.endswith(".conf") and (f == prefix + ".conf" or f.startswith(prefix + "-"))
        ]
        if not confs:
            errors.append(f"{package['name']} {package['version']}: not in {databases[0]}")
        for conf in confs:
            for value in cabal_fields(os.path.join(databases[0], conf)).get("extra-libraries", []):
                names |= set(value.split())
    return names


def relinking_section(manifest, libraries):
    """Return what the LGPL requires of an executable that links an LGPL
    library statically: where its source is, and how to relink it."""
    names = ", ".join(e["label"] for e in libraries)
    source = manifest["source"]
    revision = source["revision"]
    if revision.endswith("-dirty"):
        built_from = (
            f"a checkout of {source['url']} at revision {revision[: -len('-dirty')]}\n"
            "with uncommitted changes. Released components are built from a clean\n"
            "checkout."
        )
    else:
        built_from = f"{source['url']} at revision {revision}."
    return f"""Relinking with modified LGPL libraries

The dpm-registry executable links {names} statically,
under the GNU Lesser General Public License. You may relink it with modified
versions of these libraries. This component was built from
{built_from}

That source contains everything needed to rebuild the executable: the Nix
build pins GHC, every Haskell package and every C library. To relink with a
modified library, add an overlay that replaces its nixpkgs package (gmp or
numactl) in the package set of the executable's platform to the overlays of
distributionProject in nix/registry-component/default.nix, next to
windowsCompiler, for example

    (final: prev: lib.optionalAttrs prev.stdenv.hostPlatform.isMusl {{
      gmp = prev.gmp.overrideAttrs {{ src = /path/to/gmp; }};
    }})

GHC and the executable are then built with the modified library. Build the
component with

    nix build .#dpm-registry-component-{manifest['platform']}

The source of each library is at the address in the list below, and in the
Nix store after the build. The texts of the GNU General Public License and the
GNU Lesser General Public License are in the license section of each library."""


def describe_library(name, library):
    label = f"{name} {library['version']}"
    root = unpack(library["src"], f"lib-{name}")
    texts = []
    for file in library["licenseFiles"]:
        path = os.path.join(root, file)
        if os.path.isfile(path):
            texts.append(read_text(path))
        else:
            errors.append(f"{label}: license file {file} is missing from {library['src']}")
    return {
        "label": label,
        "license": library["license"],
        "source": library["url"],
        "texts": texts,
        "extra": [],
    }


def main():
    with open(sys.argv[1]) as f:
        manifest = json.load(f)

    packages = [describe_package(p, manifest) for p in manifest["packages"]]
    packages = sorted((p for p in packages if p), key=lambda p: p["label"].lower())

    entries = manifest["libraries"]
    for library in manifest["linkedLibraries"]:
        if library not in entries:
            errors.append(
                f"A Haskell package links the C library {library}. Add it to "
                "libraries in nix/registry-component/notices/c-code.nix."
            )
    ghc_links = ghc_link_names(manifest) - set(manifest["systemLibraries"])
    for link_name in sorted(ghc_links):
        if not any(link_name in e.get("linkNames", []) for e in entries.values()):
            errors.append(
                f"GHC links the C library -l{link_name}. Add it to libraries, with "
                "linkNames, or to systemLibraries in nix/registry-component/notices/c-code.nix."
            )
    linked = sorted(
        name
        for name, e in entries.items()
        if e.get("alwaysLinked", False)
        or name in manifest["linkedLibraries"]
        or ghc_links & set(e.get("linkNames", []))
    )
    libraries = [describe_library(name, entries[name]) for name in linked]
    lgpl = [l for name, l in zip(linked, libraries) if entries[name].get("lgpl", False)]

    if errors:
        sys.stderr.write("notices.py: the NOTICES file is not complete:\n")
        for error in errors:
            sys.stderr.write(f"  - {error}\n")
        sys.exit(1)

    out = []
    out.append(f"Third-party notices of the dpm-registry component ({manifest['platform']})")
    out.append("")
    out.append(
        "The dpm-registry executable is licensed under the Apache License 2.0, in the\n"
        "file LICENSE. It also contains the third-party software below, under the\n"
        "licenses that follow the list. The source of each one is at the address in\n"
        "the list. The build of the component generates this file."
    )
    if lgpl:
        out.append("")
        out.append(relinking_section(manifest, lgpl))
    width = max(len(e["label"]) for e in packages + libraries) + 2
    lic_width = max(len(e["license"]) for e in packages + libraries) + 2
    for title, entries in (("Haskell packages", packages), ("C libraries", libraries)):
        out.append("")
        out.append(title)
        out.append("")
        for e in entries:
            out.append(f"  {e['label']:<{width}}{e['license']:<{lic_width}}{e['source']}")

    # Each license text once, after the names of the entries that have it.
    groups = {}
    for e in packages + libraries:
        key = "\n\n".join(e["texts"])
        groups.setdefault(key, []).append(e)
    for text, entries in groups.items():
        out.append("")
        out.append(RULE)
        out.append(", ".join(e["label"] for e in entries))
        out.append(THIN_RULE)
        out.append("")
        out.append(text)
    for e in packages:
        for title, text in e["extra"]:
            out.append("")
            out.append(RULE)
            out.append(f"{e['label']}: {title}")
            out.append(THIN_RULE)
            out.append("")
            out.append(text)
    sys.stdout.write("\n".join(out) + "\n")


main()
