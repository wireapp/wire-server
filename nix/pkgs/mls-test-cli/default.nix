{ fetchFromGitHub
, rustPlatform
}:
# TODO: migrate to crate2nix once
# https://github.com/nix-community/crate2nix/issues/310 is fixed
rustPlatform.buildRustPackage rec {
  src = fetchFromGitHub {
    owner = "wireapp";
    repo = "mls-test-cli";
    rev = "6f1f5d31e7e67a998846fc24afa739843d4e2801";
    sha256 = "sha256-C/qZE6J1XZ8Nbf5c2onH69BStvfNVFPuRL/PHxaO6aQ=";
  };
  pname = "mls-test-cli";
  version = "0.16.0";
  cargoLock = {
    lockFile = "${src}/Cargo.lock";
    outputHashes = {
      "openmls-1.0.0" = "sha256-rEne2tG6YsnTNjkp+AeD6V37M2VEPgsv8qXctLoqcUg=";
    };
  };
  doCheck = false;
  # openmls (the revision core-crypto uses) calls `bool::ok_or`, which our
  # nixpkgs' rustc (1.95) still treats as the unstable `bool_to_result`
  # feature. Enable just that feature for this test-only tool.
  # TODO: remove both settings once nixpkgs rustc has `bool::ok_or` stable.
  RUSTC_BOOTSTRAP = 1;
  RUSTFLAGS = "-Zcrate-attr=feature(bool_to_result)";
}
