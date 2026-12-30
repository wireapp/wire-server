# This file provides nix attributes which can be used to build wire server
# components, the development shell, the CI Image and an image with hoogle.
#
# Most haskell dependencies come from the package set present in nixpkgs.
# However, the package set is not enough to build wire-server components and
# requires some tweaks. These tweaks are built using a few things:
#
# 1. nix/local-haskell-packages.nix: This file provides a list of overrides
# which add the local packages from this repository into the nixpkgs haskell
# package set. This file is generated using `make regen-local-nix-derivations`
# which uses cabal2nix to generate nix derivations for each haskell package in
# this repository.
#
# 2. nix/haskell-pins.nix: This file provides a list of overrides for haskell
# packages we wish to pin to a certain version, either because we have had to
# fork them or because we're using an old/new version of the package so it
# supports our use cases.
#
# 3. nix/manual-overrides.nix: This file provides a list of overrides that we
# have to manually maintain. This is different from pinned dependencies because
# it overrides packages in a few ways:
#
# 3.1. Broken packages: Some packages are marked broken in the nixpkgs package
# set, but they work if we use them with our pins or sometimes we have to
# disable their tests to make them work.
#
# 3.2: Version overrides: These are very similar to nix/haskell-pins.nix, but
# the package set itself sometimes contains newer versions of a few packages
# along with the old versions, e.g., the package set contains aeson and
# aeson_2_1_1_0. We use the latest version provided by the package set, so we
# don't have to remember to update the version here, nixpkgs will take care of
# giving us the latest version.
#
# 3.3: External dependencies: cabal2nix sometimes fails to provide the external
# dependencies like adding protobuf and mls-test-cli as buld tools. We
# need to write overrides to ensure these are present during build.
#
# 3.4: Other overrides: We may need to override haskell package derivations for
# some other reasons, like ensuring hoogle derivation produces just the
# executable. We can use nix/manual-overrides.nix for this.
#
# Using these tweaks we can get a haskell package set which has wire-server
# components and the required dependencies. We then use this package set along
# with nixpkgs' dockerTools to make derivations for docker images that we need.

{ pkgs, pkgs_24_11, bomDependenciesDrv, inputs, }:
let
  inherit (pkgs) lib;
  hlib = pkgs.haskell.lib;
  withCleanedPath = drv:
    hlib.overrideCabal drv (old: {
      src = lib.cleanSourceWith {
        src = old.src;
        filter = path: type:
          let baseName = baseNameOf (toString path);
          in baseName != "dist";
      };
    });

  gitignoreSource =
    let
      gitignoreSrc = pkgs.fetchFromGitHub {
        owner = "hercules-ci";
        repo = "gitignore.nix";
        # put the latest commit sha of gitignore Nix library here:
        rev = "a19de23b925fd8264fd7fad6454652e142fd7f73";
        # use what nix suggests in the mismatch message here:
        sha256 = "sha256:07vg2i9va38zbld9abs9lzqblz193vc5wvqd6h7amkmwf66ljcgh";
      };
    in
    (import gitignoreSrc { inherit (pkgs) lib; }).gitignoreSource;

  # Mapping from package -> [executable]
  executablesMap = {
    brig = [ "brig" "brig-index" "brig-integration" "brig-schema" ];
    cannon = [ "cannon" ];
    cargohold = [ "cargohold" "cargohold-integration" ];
    federator = [ "federator" "federator-integration" ];
    galley = [ "galley" "galley-integration" "galley-schema" "galley-migrate-data" ];
    gundeck = [ "gundeck" "gundeck-integration" "gundeck-schema" "gundeck-migrate-data" ];
    proxy = [ "proxy" ];
    spar = [ "spar" "spar-integration" "spar-schema" "spar-migrate-data" ];
    stern = [ "stern" "stern-integration" ];
    inconsistencies = [ "inconsistencies" ];
    zauth = [ "zauth" ];
    background-worker = [ "background-worker" ];
    integration = [ "integration" ];
    rabbitmq-consumer = [ "rabbitmq-consumer" ];
    test-stats = [ "test-stats" ];
    team-info = [ "team-info" ];
    wire-server-enterprise = [ "wire-server-enterprise" ];
    wire-licensing = [ "wire-licensing" ];
    migrate-features = [ "migrate-features" ];
    mlsstats = [ "mlsstats" ];
  };

  inherit (lib) attrsets;

  pinnedPackages = import ./haskell-pins.nix {
    inherit lib inputs;
  };

  localPackages = { enableOptimization, enableDocs, enableTests }: hsuper: hself:
    # The default packages are expected to have optimizations and docs turned
    # on.
    let
      defaultPkgs = import ./local-haskell-packages.nix hsuper hself;

      # append `-Werror` to ghc options for all packages.
      # failOnAllWarnings implies `-Wall`, which overrides any `-Wno-*` from the package cabal file.
      # https://github.com/NixOS/nixpkgs/blob/1e411c55166539b130b330dafcc4034152f8d4fd/pkgs/development/haskell-modules/lib/compose.nix#L327
      werror = _: (drv: hlib.appendConfigureFlag drv "--ghc-option=-Werror");
      opt = _: drv:
        if enableOptimization
        then drv
        else
        # We need to explicitly add `-O0` because all the cabal files
        # explicitly have `-O2` in them
          hlib.appendConfigureFlag (hlib.disableOptimization drv) "--ghc-option=-O0";
      tests = _: drv:
        if enableTests
        then drv
        else hlib.dontCheck drv;
      docs = _: drv:
        if enableDocs
        then drv
        else hlib.dontHaddock drv;

      bench = _: drv:
        hlib.doBenchmark drv;

      maintainer = _: drv:
        drv.overrideAttrs (old: {

          meta = old.meta or { } // {
            homepage = "https://github.com/wireapp";
            maintainers = [{
              name = "wireapp";
              email = "backend@wire.com";
              github = "wireapp";
              githubId = 16047324;
            }];
          };
        });

      overrideAll = fn: overrides:
        attrsets.mapAttrs fn overrides;
    in
    lib.lists.foldr overrideAll defaultPkgs [
      maintainer
      werror
      opt
      docs
      tests
      bench
    ];

  manualOverrides = import ./manual-overrides.nix (with pkgs; {
    inherit (pkgs) libsodium protobuf fetchpatch fetchurl curl pkg-config postgresql openssl icu stdenv;
    inherit hlib mls-test-cli;
  });

  # 'Test.Wire.API.Routes.OAuthScopes' checks the OAuth scopes nginz enforces
  # against the ones the swagger docs advertise, so it needs
  # charts/nginz/values.yaml at compile time.  Only a package's own directory is
  # copied into the build sandbox, so splice the chart in -- and by making it
  # part of 'src', changing the chart also invalidates the build.
  wireApiWithNginzChart = hself: hsuper: {
    wire-api = hlib.overrideCabal hsuper.wire-api (old: {
      src = pkgs.runCommand "wire-api-src" { } ''
        cp -r ${old.src} $out
        chmod -R u+w $out
        mkdir -p $out/test/unit/generated
        cp ${../charts/nginz/values.yaml} $out/test/unit/generated/nginz-values.yaml
      '';
    });
  };

  executables = hself: hsuper:
    attrsets.genAttrs (builtins.attrNames executablesMap) (e: withCleanedPath hsuper.${e});

  staticExecutables = hself: hsuper:
    attrsets.mapAttrs'
      (name: _:
        attrsets.nameValuePair "${name}-static" (hlib.justStaticExecutables hsuper."${name}")
      )
      executablesMap;

  hPkgs = localMods@{ enableOptimization, enableDocs, enableTests }: pkgs.haskellPackages.override {
    overrides = lib.composeManyExtensions [
      pinnedPackages
      (localPackages localMods)
      wireApiWithNginzChart
      manualOverrides
      executables
      staticExecutables
    ];
  };

  extractExec = localMods@{ enableOptimization, enableDocs, enableTests }: hPkgName: execName:
    pkgs.stdenv.mkDerivation {
      name = execName;
      buildInputs = [ (hPkgs localMods)."${hPkgName}-static" ];
      phases = "installPhase";
      installPhase = ''
        mkdir -p $out/bin
        cp "${(hPkgs localMods)."${hPkgName}-static"}/bin/${execName}" "$out/bin/${execName}"
      '';
    };

  # We extract static executables out of the output of building the packages
  # so they don't depend on all the haskell dependencies. These exectuables
  # are "static" from the perspective of ghc, i.e. they don't dynamically
  # depend on other haskell packages but they still dynamically depend on C
  # dependencies like openssl, libxml2, etc. Doing this makes the
  # final images that we generate much smaller as we don't have to carry
  # around so files for all haskell packages.
  staticExecs = localMods@{ enableOptimization, enableDocs, enableTests }:
    let
      nested = attrsets.mapAttrs
        (hPkgName: execNames:
          attrsets.genAttrs execNames (extractExec localMods hPkgName)
        )
        executablesMap;
      unnested = lib.lists.foldr (x: y: x // y) { } (attrsets.attrValues nested);
    in
    unnested;

  # Docker tools doesn't create tmp directories but some processes need this
  # and so we have to create it ourself.
  tmpDir = pkgs.runCommand "tmp-dir" { } ''
    mkdir -p $out/tmp
    mkdir -p $out/var/tmp
  '';

  brig-templates = pkgs.stdenvNoCC.mkDerivation {
    name = "brig-templates";
    src = ../libs/wire-subsystems/templates;
    installPhase = ''
      mkdir -p $out/usr/share/wire
      cp -r $src $out/usr/share/wire/templates
    '';
  };

  integration-dynamic-backends-db-schemas = pkgs.writeShellApplication {
    name = "integration-dynamic-backends-db-schemas.sh";
    text = "${builtins.readFile ../integration/scripts/integration-dynamic-backends-db-schemas.sh}";
    runtimeInputs = [ pkgs.parallel ];
    checkPhase = "";
  };

  integration-dynamic-backends-brig-index = pkgs.writeShellApplication {
    name = "integration-dynamic-backends-brig-index.sh";
    text = "${builtins.readFile ../integration/scripts/integration-dynamic-backends-brig-index.sh}";
    runtimeInputs = [ pkgs.parallel ];
    checkPhase = "";
  };

  integration-dynamic-backends-ses = pkgs.writeShellApplication {
    name = "integration-dynamic-backends-ses.sh";
    text = "${builtins.readFile ../integration/scripts/integration-dynamic-backends-ses.sh}";
    runtimeInputs = [ pkgs.parallel pkgs.awscli2 ];
    checkPhase = "";
  };

  integration-dynamic-backends-s3 = pkgs.writeShellApplication {
    name = "integration-dynamic-backends-s3.sh";
    text = "${builtins.readFile ../integration/scripts/integration-dynamic-backends-s3.sh}";
    runtimeInputs = [ pkgs.parallel pkgs.awscli2 ];
    checkPhase = "";
  };

  integration-dynamic-backends-vhosts = pkgs.writeShellApplication {
    name = "integration-dynamic-backends-vhosts.sh";
    text = "${builtins.readFile ../integration/scripts/integration-dynamic-backends-vhosts.sh}";
    runtimeInputs = [ pkgs.parallel ];
    checkPhase = "";
  };

  # Some images require extra things which is not possible to specify using
  # cabal file dependencies, so cabal2nix cannot automatically add these.
  #
  # extraContents :: Map Exe Derivation -> Map Text [Derivation]
  extraContents = exes: {
    brig = [ brig-templates ];
    brig-integration = [ brig-templates pkgs.mls-test-cli pkgs.awscli2 ];
    galley-integration = [ pkgs.mls-test-cli pkgs.awscli2 ];
    stern-integration = [ pkgs.awscli2 ];
    gundeck-integration = [ pkgs.awscli2 ];
    cargohold-integration = [ pkgs.awscli2 ];
    spar-integration = [ pkgs.awscli2 ];
    federator-integration = [ pkgs.awscli2 ];
    integration = with exes; [
      brig
      brig-index
      brig-schema
      cannon
      cargohold
      federator
      galley
      galley-schema
      gundeck
      gundeck-schema
      proxy
      spar
      spar-schema
      stern
      brig-templates
      background-worker
      wire-server-enterprise
      wire-licensing
      pkgs.nginz
      pkgs.mls-test-cli
      pkgs.awscli2
      pkgs.vacuum-go
      pkgs.iproute2
      pkgs.lsof
      pkgs.postgresql
      integration-dynamic-backends-db-schemas
      integration-dynamic-backends-brig-index
      integration-dynamic-backends-ses
      integration-dynamic-backends-s3
      integration-dynamic-backends-vhosts
    ];
    test-stats = [ pkgs.awscli2 pkgs.jq ];
  };

  # useful to poke around a container during a 'kubectl exec'
  debugUtils = with pkgs; [
    bashInteractive
    gnugrep
    coreutils
    dig
    curl
    less
    gnutar
    gzip
    openssl
    nix-output-monitor
    which
  ];

  # quay.io/wire/wire-licensing does not exist yet: quay does not
  # auto-create repositories, so skopeo's blob-exists check fails with
  # "authentication required" and the CI image upload aborts. Exclude the
  # standalone image until the repository is created (private, CI robot
  # write access) — then empty this list. The CLI itself still ships in
  # the `integration` image via staticExecs.
  excludedImages = [ "wire-licensing" ];

  images = localMods@{ enableOptimization, enableDocs, enableTests }:
    let
      exes = staticExecs localMods;
      allImages = builtins.removeAttrs
        (attrsets.mapAttrs
          (execName: drv:
            pkgs.dockerTools.streamLayeredImage {
              name = "quay.io/wire/${execName}";
              maxLayers = 10;
              contents = [
                pkgs.cacert
                pkgs.iana-etc
                pkgs.dumb-init
                pkgs.dockerTools.fakeNss
                pkgs.dockerTools.usrBinEnv
                drv
                tmpDir
              ] ++ debugUtils ++ pkgs.lib.optionals (builtins.hasAttr execName (extraContents exes)) (builtins.getAttr execName (extraContents exes));
              # Any mkdir running in this step won't actually make it to the image,
              # hence we use the tmpDir derivation in the contents
              fakeRootCommands = ''
                chmod 1777 tmp
                chmod 1777 var/tmp
              '';
              config = {
                Entrypoint = [ "${pkgs.dumb-init}/bin/dumb-init" "--" "${drv}/bin/${execName}" ];
                Env = [
                  "SSL_CERT_FILE=/etc/ssl/certs/ca-bundle.crt"
                  "LOCALE_ARCHIVE=${pkgs.glibcLocales}/lib/locale/locale-archive"
                  "LANG=en_GB.UTF-8"
                  # Use stable conventions for tracing http in opentelemetry
                  # https://opentelemetry.io/blog/2023/http-conventions-declared-stable/#migration-plan
                  "OTEL_SEMCONV_STABILITY_OPT_IN=http"
                ];
                User = "65534";
              };
            }
          )
          exes)
        excludedImages;
    in
    allImages
    // {
      all = pkgs.linkFarm "all-images" (attrsets.mapAttrsToList
        (name: path:
          { inherit name path; }
        )
        allImages);
    };

  # The compiled unit tests of the local packages, without running them:
  # bin/<test-suite> and the sources of the package in src/
  #
  # Nix runs the tests of a package while building it, but does not keep the test
  # binaries. So if a package is cached, there is no way to run its tests again
  # or to get their output. Use runUnitTests to run them.
  unitTestBinaries =
    let
      hasTests = drv: drv.getCabalDeps.testHaskellDepends != [ ];
      testBinaries = name: drv: drv.overrideAttrs (_: {
        pname = "${name}-unit-test-binaries";

        # Some tests have the path of their sample files compiled in. Compile
        # them in the output, so that these paths still exist afterwards.
        postUnpack = ''
          mkdir -p "$out"
          mv "$sourceRoot" "$out/src"
          sourceRoot="$out/src"
        '';

        # The tests are only compiled if doCheck is set, so keep it and skip the
        # check itself.
        checkPhase = ":";

        installPhase = ''
          for output in $(getAllOutputNames); do
            mkdir -p "''${!output}"
          done
          mkdir -p "$out/bin"
          for suite in $(sed -nE 's/^test-suite +([^ ]+).*/\1/p' ./*.cabal); do
            cp "dist/build/$suite/$suite" "$out/bin/"
          done
          rm -rf dist Setup Setup.hi Setup.o
          # Links to files outside of the package, e.g. .ormolu
          find . -xtype l -delete
        '';
      });
    in
    attrsets.mapAttrs testBinaries
      (attrsets.filterAttrs (_: hasTests)
        (attrsets.genAttrs wireServerPackages (e: haskellPackagesUnoptimizedNoDocs.${e})));

  # Runs the unit tests of all local packages, or only of the packages given as
  # arguments. Does not need a checkout of this repository.
  runUnitTests = pkgs.writeShellApplication {
    name = "run-unit-tests";
    runtimeInputs = [ pkgs.coreutils pkgs.diffutils pkgs.mls-test-cli ];
    text = ''
      export LANG=C.UTF-8

      declare -A binaries=(
        ${lib.concatStringsSep "\n  " (attrsets.mapAttrsToList (name: drv: "[${name}]=${drv}") unitTestBinaries)}
      )

      if (($# > 0)); then
        packages=("$@")
      else
        mapfile -t packages < <(printf '%s\n' "''${!binaries[@]}" | sort)
      fi

      for package in "''${packages[@]}"; do
        if [[ ! -v binaries[$package] ]]; then
          echo "ERROR: no unit tests for package $package" >&2
          exit 2
        fi
      done

      workdir=$(mktemp -d)
      trap 'rm -rf "$workdir"' EXIT

      failed=()
      for package in "''${packages[@]}"; do
        # Tests expect to run in the root directory of their package, and some
        # write files there.
        cp -r "''${binaries[$package]}/src" "$workdir/$package"
        chmod -R u+w "$workdir/$package"
        for suite in "''${binaries[$package]}"/bin/*; do
          name="$package:$(basename "$suite")"
          echo "=== $name"
          # Kill suites that hang, so that the others still run. The slowest
          # suite takes about a minute.
          timeout --verbose --kill-after=30s 10m \
            env -C "$workdir/$package" "$suite" </dev/null || failed+=("$name")
        done
      done

      if ((''${#failed[@]} > 0)); then
        echo "=== FAILED: ''${failed[*]}"
        exit 1
      fi
      echo "=== All unit tests passed"
    '';
  };

  localModsEnableAll = {
    enableOptimization = true;
    enableDocs = true;
    enableTests = true;
  };
  localModsOnlyTests = {
    enableOptimization = false;
    enableDocs = false;
    enableTests = true;
  };
  localModsOnlyDocs = {
    enableOptimization = false;
    enableDocs = true;
    enableTests = false;
  };

  imagesList = pkgs.writeTextFile {
    name = "imagesList";
    text = "${lib.concatStringsSep "\n" (lib.subtractLists excludedImages (builtins.attrNames (staticExecs localModsEnableAll)))}";
  };
  wireServerPackages = (builtins.attrNames (localPackages localModsEnableAll { } { }));

  # Haddock for the hoogle image: the image serves the hoogle database and
  # haddock HTML (nixpkgs hoogle.nix).  The quickjump index is not needed
  # for hoogle search: galley's haddock has hung indefinitely in CI right
  # before "Documentation created" (task timed out after 1h10m).  Haddock
  # (and the -O0 compile) are also forced serial: parallel haddock
  # (-j$NIX_BUILD_CORES) is the prime deadlock suspect.  This only affects
  # the hoogle image, not the production docker images (built from
  # imagesNoDocs, enableDocs = false).
  hoogleHaddockOverrides = hself: hsuper:
    builtins.mapAttrs
      (_: drv:
        hlib.overrideCabal
          (hlib.disableParallelBuilding drv)
          (old: { doHaddockQuickjump = false; }))
      (lib.genAttrs wireServerPackages (name: hsuper.${name}));

  hoogle = ((hPkgs localModsOnlyDocs).extend hoogleHaddockOverrides).hoogleWithPackages
    (p: builtins.map (e: p.${e}) wireServerPackages);

  # More about dockerTools.streamLayeredImage:
  # https://nixos.org/manual/nixpkgs/unstable/#ssec-pkgs-dockerTools-streamLayeredImage
  hoogleImage = pkgs.dockerTools.streamLayeredImage {
    name = "quay.io/wire/wire-server-hoogle";
    maxLayers = 50;
    contents = [
      pkgs.cacert
      pkgs.coreutils
      pkgs.bashInteractive
      pkgs.dumb-init
      pkgs.dockerTools.fakeNss
      pkgs.dockerTools.usrBinEnv
      hoogle
    ];
    config = {
      Entrypoint = [ "${pkgs.dumb-init}/bin/dumb-init" "--" "${hoogle}/bin/hoogle" "server" "--local" "--host=*" ];
      Env = [ "SSL_CERT_FILE=/etc/ssl/certs/ca-bundle.crt" ];
      User = "65534";
    };
  };

  # Tools common between CI and developers
  commonTools = [
    pkgs.cabal2nix
    pkgs.gnumake
    pkgs.gnused
    pkgs.parallel
    pkgs.ripgrep
    pkgs.kubernetes-helm
    pkgs.helmfile
    pkgs.hlint
    pkgs.jq
    pkgs.yq
    pkgs.kubectl
    pkgs.kubelogin-oidc
    pkgs.nixpkgs-fmt
    pkgs.openssl
    pkgs.haskellPackages.ormolu
    pkgs.vacuum-go
    pkgs.shellcheck
    pkgs.treefmt
    pkgs.gawk
    pkgs.cfssl
    pkgs.awscli2
    (hlib.justStaticExecutables pkgs.haskellPackages.cabal-fmt)
    (hlib.justStaticExecutables pkgs.haskellPackages.headroom)
    (hlib.justStaticExecutables pkgs.haskellPackages.weeder)
  ] ++ pkgs.lib.optionals pkgs.stdenv.isLinux [
    pkgs.skopeo
  ];

  # Building an image which can do nix builds is hard. This is programmed
  # nicely in docker.nix at the root of https://github.com/nixos/nix. We get
  # this file using "${pkgs.nix.src}/docker.nix" so we don't have to also pin
  # the nix repository along with the nixpkgs repository.
  ciImage = import "${pkgs.nixVersions.latest.src}/docker.nix" {
    inherit pkgs;
    name = "quay.io/wire/wire-server-ci";
    maxLayers = 2;
    nix = pkgs.nixVersions.latest;
    # We don't need to push the "latest" tag, every step in CI should depend
    # deterministically on a specific image.
    tag = null;
    bundleNixpkgs = false;
    extraPkgs = commonTools ++ [ pkgs.cachix ];
    nixConf = {
      experimental-features = "nix-command flakes";
    };
  };

  shell = (hPkgs localModsOnlyTests).shellFor {
    doBenchmark = true;
    packages = p: builtins.map (e: p.${e}) wireServerPackages;
  };
  ghcWithPackages = shell.nativeBuildInputs ++ shell.buildInputs;

  profileEnv = pkgs.writeTextFile {
    name = "profile-env";
    destination = "/.profile";
    # This gets sourced by direnv. Set NIX_PATH, so `nix-shell` uses the same nixpkgs as here.
    text = ''
      export NIX_PATH=nixpkgs=${toString pkgs.path}
    '' + pkgs.lib.optionalString pkgs.stdenv.isLinux ''
      export LOCALE_ARCHIVE=${pkgs.glibcLocales}/lib/locale/locale-archive
    '';
  };

  allImages = pkgs.linkFarm "all-images" (images localModsEnableAll);

  haskellPackages = hPkgs localModsEnableAll;
  haskellPackagesUnoptimizedNoDocs = hPkgs localModsOnlyTests;

  localPkgs = map (e: (hPkgs localModsEnableAll).${e}) wireServerPackages;
  bomDependencies = bomDependenciesDrv pkgs localPkgs haskellPackages;

  devEnvPkgs = commonTools ++ [
    pkgs.bash
    pkgs.crate2nix
    pkgs.dash
    (pkgs.haskell-language-server.override { supportedGhcVersions = [ "910" ]; })
    pkgs.ghcid
    pkgs.kind
    pkgs.netcat
    pkgs.niv
    pkgs.haskell.packages.ghc912.apply-refact
    (pkgs.python3.withPackages
      (ps: with ps; [
        black
        bokeh
        flake8
        ipdb
        ipython
        protobuf
        pylint
        pyyaml
        requests
        websockets
      ]))
    pkgs.rsync
    pkgs.wget
    pkgs.nginz
    pkgs.rabbitmqadmin
    pkgs.postgresql

    pkgs_24_11.cabal-install
    pkgs.nix-prefetch-git
    pkgs.haskellPackages.cabal-plan
    pkgs.lsof
    profileEnv
  ]
    ++ ghcWithPackages
    ++ pkgs.lib.optionals pkgs.stdenv.isLinux [
    # linux-only, not strictly required tools
    pkgs.docker-compose
  ];
in
{
  inherit ciImage hoogleImage allImages haskellPackages haskellPackagesUnoptimizedNoDocs unitTestBinaries runUnitTests imagesList bomDependencies devEnvPkgs;

  images = images localModsEnableAll;
  imagesUnoptimizedNoDocs = images localModsOnlyTests;
  # Used for production images, ensure that optimizations and tests are always
  # enabled!
  imagesNoDocs = images {
    enableOptimization = true;
    enableTests = true;
    enableDocs = false;
  };

  devEnv = pkgs.buildEnv {
    name = "wire-server-dev-env";
    ignoreCollisions = true;
    paths = devEnvPkgs;
  };

  inherit brig-templates;
} // attrsets.genAttrs wireServerPackages (e: (hPkgs localModsEnableAll).${e})
