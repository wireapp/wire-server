{ libsodium, protobuf, hlib, mls-test-cli, fetchurl, curl, pkg-config, postgresql, openssl, icu, stdenv, ... }:
# FUTUREWORK: Figure out a way to detect if some of these packages are not
# actually marked broken, so we can cleanup this file on every nixpkgs bump.
hself: hsuper: {
  # ----------------
  # tests don't pass
  # (these are in general not fine they need to be investigated)
  # FUTUREWORK: investigate whether all of these tests need to fail
  # ----------------

  # This bump is needed for using hasql2
  QuickCheck = hsuper.QuickCheck_2_18_0_0;
  quickcheck-instances = hsuper.quickcheck-instances_0_4;

  # Tests not compatible with latest Quickcheck
  dlist = hlib.dontCheck hsuper.dlist; # Has duplicate instances
  primitive-unlifted = hlib.dontCheck hsuper.primitive-unlifted;
  split = hlib.dontCheck hsuper.split;

  # Local macOS workaround: tests fail because the nixpkgs ICU knows more Unicode blocks than this text-icu
  text-icu = hlib.dontCheck hsuper.text-icu;

  # Jail breaks for QuickCheck
  ChasingBottoms = hlib.doJailbreak hsuper.ChasingBottoms;
  attoparsec = hlib.doJailbreak hsuper.attoparsec;
  bytestring-strict-builder = hlib.doJailbreak hsuper.bytestring-strict-builder;
  bytestring-tree-builder = hlib.doJailbreak hsuper.bytestring-tree-builder;
  cassava = hlib.doJailbreak hsuper.cassava;
  cborg = hlib.doJailbreak hsuper.cborg;
  extra = hlib.doJailbreak hsuper.extra;
  fgl = hlib.doJailbreak hsuper.fgl;
  graphviz = hlib.doJailbreak hsuper.graphviz;
  hedgehog-quickcheck = hlib.doJailbreak hsuper.hedgehog-quickcheck;
  http-api-data = hlib.doJailbreak hsuper.http-api-data;
  integer-conversion = hlib.doJailbreak hsuper.integer-conversion;
  lrucaching = hlib.doJailbreak hsuper.lrucaching;
  lzma = hlib.doJailbreak hsuper.lzma;
  openapi3 = hlib.doJailbreak hsuper.openapi3;
  optparse-applicative = hlib.doJailbreak hsuper.optparse-applicative;
  psqueues = hlib.doJailbreak hsuper.psqueues;
  quickcheck-state-machine = hlib.dontCheck (hlib.markUnbroken (hlib.doJailbreak hsuper.quickcheck-state-machine)); # Tests are broken for some other reason, not investigated
  servant = hlib.doJailbreak hsuper.servant;
  servant-client = hlib.doJailbreak hsuper.servant-client;
  servant-client-core = hlib.doJailbreak hsuper.servant-client-core;
  stm-containers = hlib.doJailbreak hsuper.stm-containers;
  string-interpolate = hlib.doJailbreak hsuper.string-interpolate;
  tasty-hspec = hlib.doJailbreak hsuper.tasty-hspec;
  text-builder = hlib.doJailbreak hsuper.text-builder;
  text-builder-core = hlib.doJailbreak hsuper.text-builder-core;
  time-compat = hlib.doJailbreak hsuper.time-compat;
  uuid = hlib.doJailbreak hsuper.uuid;
  vector = hlib.doJailbreak hsuper.vector;

  # Also quickcheck, but these are deps of pqi-native, which might not get used.
  ptr = hlib.doJailbreak hsuper.ptr;
  ptr-peeker = hlib.doJailbreak hsuper.ptr-peeker;
  testcontainers = hlib.doJailbreak hsuper.testcontainers;

  # test suite doesn't compile and needs network access
  bloodhound = hlib.dontCheck hsuper.bloodhound;

  # tests need network access, cabal2nix disables haddocks
  cql-io = hlib.doHaddock (hlib.dontCheck hsuper.cql-io);

  # Tests fail, don't know why
  sandwich = hlib.dontCheck hsuper.sandwich;

  # Tests require a running redis
  # hedis caps tls <2.5, which https://github.com/informatikr/hedis/pull/278 changes to <2.6
  hedis = hlib.doJailbreak (hlib.dontCheck hsuper.hedis);

  HaskellNet = hlib.dontCheck hsuper.HaskellNet;

  # Tests require a running postgresql
  hasql = hlib.dontCheck hsuper.hasql;
  pqi-native = hlib.dontCheck hsuper.pqi-native;
  pqi-ffi = hlib.dontCheck hsuper.pqi-ffi;

  # The library builds with hasql-1.10.x, but its packaged test suite still
  # uses older hasql APIs.
  hasql-resource-pool = hlib.dontCheck hsuper.hasql-resource-pool;
  hasql-migration = hlib.markUnbroken (hlib.doJailbreak (hlib.dontCheck hsuper.hasql-migration));
  hasql-transaction = hlib.dontCheck hsuper.hasql-transaction;
  postgresql-binary = hlib.dontCheck (hsuper.postgresql-binary_0_15_0_1);
  monad-logger-aeson = hlib.markUnbroken (hlib.dontCheck hsuper.monad-logger-aeson);
  # Integration tests require a PostgreSQL server on localhost:5432.
  arbiter-hasql = hlib.dontCheck hsuper.arbiter-hasql;
  arbiter-simple = hlib.dontCheck hsuper.arbiter-simple;
  arbiter-worker = hlib.dontCheck hsuper.arbiter-worker;
  arbiter-migrations = hlib.dontCheck hsuper.arbiter-migrations;

  # Test fixtures don't seem to be bundled for Hackage
  hsaml2 = hlib.dontCheck (hsuper.hsaml2);

  # ---------------------
  # need to be jailbroken
  # (these need to be fixed upstream eventually)
  # FUTUREWORK: fix the dependency bounds upstream
  # ---------------------
  bytestring-arbitrary = hlib.markUnbroken (hlib.doJailbreak hsuper.bytestring-arbitrary);
  lens-datetime = hlib.markUnbroken (hlib.doJailbreak hsuper.lens-datetime);
  postie = hlib.doJailbreak hsuper.postie;
  # added servant-openapi3 because the version bounds of some dependent packages
  # of our pin exclude the versions in our current nixpkgs
  servant-openapi3 = hlib.doJailbreak (hlib.dontCheck hsuper.servant-openapi3);
  amazonka-s3-streaming = hlib.doJailbreak hsuper.amazonka-s3-streaming;

  # the libsodium haskell library is incompatible with the new version of the libsodium c library
  # that nixpkgs has - this downgrades libsodium from 1.0.19 to 1.0.18
  libsodium = hlib.markUnbroken (hlib.addPkgconfigDepend hsuper.libsodium (
    libsodium.overrideAttrs (old:
      rec {
        # we don't care for the patches for mingw and for 1.0.19
        patches = [ ];
        version = "1.0.18";
        src = fetchurl {
          url = "https://download.libsodium.org/libsodium/releases/${old.pname}-${version}.tar.gz";
          hash = "sha256-b1BEkLNCpPikxKAvybhmy++GItXfTlRStGvhIeRmNsE=";
        };
      }
    )));

  # ------------------------------------
  # okay but marked broken (nixpkgs bug)
  # (we can unfortunately not do anything here but update nixpkgs)
  # ------------------------------------
  # /proc doesn't exist on macOS, so skip tests there
  system-linux-proc = (if stdenv.isDarwin then hlib.dontCheck else (x: x))
    (hlib.markUnbroken hsuper.system-linux-proc);
  # FSEvents doesn't work in nix sandbox on macOS; on Linux inotify works fine
  fsnotify = (if stdenv.isDarwin then hlib.dontCheck else (x: x))
    (hlib.markUnbroken hsuper.fsnotify);

  # Federator monitor tests use fsnotify which doesn't work in nix sandbox on macOS
  federator = (if stdenv.isDarwin then hlib.dontCheck else (x: x)) hsuper.federator;

  # -----------------
  # version overrides
  # (these are fine but will probably need to be adjusted in a future nixpkgs update)
  # -----------------
  # warp requires curl in its testsuite
  warp = hlib.addTestToolDepends hsuper.warp [ curl ];

  http-semantics = hsuper.http-semantics_0_4_0;
  network-run = hsuper.network-run_0_5_0;
  http2 = hsuper.http2_5_4_0;
  mlkem = hlib.dontCheck (hlib.markUnbroken hsuper.mlkem);
  # crypton 2.x and its dependent packages use Hackage pins in nix/haskell-pins.nix
  # because nixos-26.05 provides no crypton 2.x.
  # The pinned amazonka-core rev caps crypton <1.2, a bound that main replaces with
  # ^>=2.0 || ^>=2.1.
  amazonka-core = hlib.doJailbreak hsuper.amazonka-core;
  # Jailbreak keeps warp-tls 3.4.14, whose tls <2.5 bound excludes tls 2.5, because 3.4.19
  # requires warp >=3.4.18 and network >=3.2.12 despite allowing tls <2.7.
  warp-tls = hlib.doJailbreak hsuper.warp-tls;
  # Revision 3 of crypton-connection 0.4.6 permits tls <2.6 and crypton-x509-* <1.11,
  # which aren't permitted by nixpkgs revision 1.
  crypton-connection = hlib.doJailbreak hsuper.crypton-connection_0_4_6;
  wreq = hlib.dontCheck hsuper.wreq_0_5_4_5;

  # -----------------
  # flags and patches
  # (these are fine)
  # -----------------
  # crypton 2.x: ChaChaPoly1305.initialize takes a checked Key and cannot fail
  cryptostore = hlib.addBuildDepends (hlib.dontCheck (hlib.appendConfigureFlags (hlib.appendPatch hsuper.cryptostore ./patches/cryptostore-crypton-2-chachapoly-key.patch) [ "-fuse_crypton" ]))
    [ hself.crypton hself.crypton-x509 hself.crypton-x509-validation hself.crypton-asn1-encoding hself.crypton-asn1-types hself.crypton-pem hself.time-hourglass ];
  # doJailbreak because upstreams requires a specific crypton-connection version we don't have
  hoogle = hlib.justStaticExecutables (hlib.dontCheck (hsuper.hoogle));

  # Extra dependencies/flags for local packages
  http2-manager = hlib.disableCabalFlag hsuper.http2-manager "test-trailing-dot";
  sodium-crypto-sign = hlib.addPkgconfigDepend hsuper.sodium-crypto-sign libsodium.dev;
  text-icu-translit = hlib.addPkgconfigDepend hsuper.text-icu-translit icu;
  types-common-journal = hlib.addBuildTool hsuper.types-common-journal protobuf;
  wire-api = hlib.addBuildTool hsuper.wire-api mls-test-cli;
  wire-message-proto-lens = hlib.addBuildTool hsuper.wire-message-proto-lens protobuf;
  postgresql-libpq = hlib.overrideCabal
    (hlib.enableCabalFlag hsuper.postgresql-libpq "use-pkg-config")
    (drv: {
      libraryHaskellDepends = with hself; [
        base
        bytestring
        postgresql-libpq-pkgconfig
        unix
      ];
    });

  # ---------------------------------------
  # GHC 9.12
  # ---------------------------------------
  # The test suite needs singletons-base-code-generator, which is marked broken.
  singletons-base = hlib.dontCheck hsuper.singletons-base;
  # Golden test output differs: GHC 9.12 attaches a source location to exceptions.
  hspec-junit-formatter = hlib.dontCheck hsuper.hspec-junit-formatter;
  # base < 4.21 upper bounds
  polysemy-conc = hlib.doJailbreak hsuper.polysemy-conc;
  polysemy-resume = hlib.doJailbreak hsuper.polysemy-resume;
  polysemy-test = hlib.doJailbreak hsuper.polysemy-test;
  polysemy-time = hlib.doJailbreak hsuper.polysemy-time;
}
