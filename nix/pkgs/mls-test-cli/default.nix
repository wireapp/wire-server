{ fetchFromGitHub
, rustPlatform
}:
# TODO: migrate to crate2nix once
# https://github.com/nix-community/crate2nix/issues/310 is fixed
rustPlatform.buildRustPackage rec {
  src = fetchFromGitHub {
    owner = "wireapp";
    repo = "mls-test-cli";
    rev = "7e6dc2bc45ce052a64daf7c2110a286e8cb87c9c";
    sha256 = "sha256-H3e/cKRewnl1Dr3QH9pO2zk5fqFGLkdaPZcFCu6FViQ=";
  };
  pname = "mls-test-cli";
  version = "0.17.0";
  cargoLock = {
    lockFile = "${src}/Cargo.lock";
    outputHashes = {
      "openmls-1.0.0" = "sha256-rEne2tG6YsnTNjkp+AeD6V37M2VEPgsv8qXctLoqcUg=";
    };
  };
  # OpenMLS uses bool::ok_or, which is unstable on the pinned Rust compiler.
  # Recheck the versioned path and replacements when bumping OpenMLS.
  # Remove this patch once the pinned OpenMLS source builds with our toolchain
  # without it.
  postPatch = ''
    substituteInPlace "$cargoDepsCopy/openmls_traits-0.2.0/src/mldsa.rs" \
      --replace-fail '.ok_or(CryptoError::InvalidSignature)' '.then_some(()).ok_or(CryptoError::InvalidSignature)' \
      --replace-fail '.ok_or(CryptoError::MismatchKeypair)' '.then_some(()).ok_or(CryptoError::MismatchKeypair)'
  '';
  doCheck = false;
}
