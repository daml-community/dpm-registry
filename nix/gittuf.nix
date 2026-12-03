final: prev: {
  gittuf = (prev.gittuf.override { buildGoModule = final.buildGo127Module; }).overrideAttrs (_: rec {
    version = "0.18.0";
    src = final.fetchFromGitHub {
      owner = "gittuf";
      repo = "gittuf";
      tag = "v${version}";
      hash = "sha256-a7vcC6oNcdowM+9J4I66qkFjPktzbwCv3IbsO1Me/dM=";
    };
    vendorHash = "sha256-wydhdcmdrmo9Gezopt+gN1nPRGm/T2yPxjfLwcMGW14=";
    # Remove only the documentation generator `cli`. The postInstall of the
    # nixpkgs package also removes `sandbox`, which 0.18.0 does not build.
    postInstall = "rm $out/bin/cli";
  });
}
