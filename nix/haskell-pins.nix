# How to add a git pin:
#
# 1. Add the target git repo to the inputs section of flake.nix like this:
#   <name-of-the-repo> = {
#     url = "github:<owner>/<repo>?rev=<sha>";
#     flake = false;
#   };
# 2. If your target git repository has only package with the cabal file at the
# root, add it like this under 'gitPins':
#     <name-of-the-package> = {
#       src = inputs.<name-of-the-repo>;
#     };
#
# 3. If your target git repsitory has many packages, add it like this under 'gitPins':
#
#    <name-of-git-repo> = {
#      src = inputs.<name-of-the-repo>;
#      packages =  {
#        <name-of-package1> = "<relative-path-to-package1>";
#        <name-of-package2> = "<relative-path-to-package2>";
#        <name-of-package3> = "<relative-path-to-package3>";
#      };
#    };
#
# How to update a git pin:
#
# 1. Determine the new commit ID/SHA of the git repository that you want to pin
# and update the 'rev' param in the URL in the inputs section of the flake.nix.
#
# How to add a hackage pin:
#
# 1. Add your package like this, under 'hackagePins':
#    <package-name> = {
#      version = "<version>";
#      sha256 = "";
#    };
#
# 2. Run 'nix build '.#wireServer.haskellPackagesUnoptimizedNoDocs.<your-packge-name>'.
# This should produce an error saying expected sha <something with a lot of
# 'A's> and the actual sha. Replace the empty string in 'sha256' with the actual
# sha.
#
# How to update a hackage pin:
#
# 1. Update version number.
# 2. Make the 'sha256' blank string.
# 3. Run step 2. from how to add a hackage pin.
{ lib, inputs }: hself: hsuper:
let
  gitPins = {
    # ----------------
    # maintained by us
    # ----------------

    # None

    # --------------------
    # END maintained by us
    # --------------------

    arbiter = {
      src = inputs.arbiter;
      packages = {
        arbiter-core = "arbiter-core";
        arbiter-hasql = "arbiter-hasql";
        arbiter-migrations = "arbiter-migrations";
        arbiter-simple = "arbiter-simple";
        arbiter-test-common = "arbiter-test-common";
        arbiter-worker = "arbiter-worker";
        arbiter-worker-testkit = "arbiter-worker-testkit";
      };
    };

    bloodhound = {
      src = inputs.bloodhound;
    };


    # Our fork because we need to a few special things
    http-client = {
      src = inputs.http-client;
      packages = {
        "http-client" = "http-client";
        "http-client-tls" = "http-client-tls";
        "http-client-openssl" = "http-client-openssl";
        "http-conduit" = "http-conduit";
      };
    };

    # PR: https://github.com/hspec/hspec-wai/pull/49
    hspec-wai = {
      src = inputs.hspec-wai;
    };

    # PR: https://gitlab.com/twittner/cql/-/merge_requests/11
    cql = {
      src = inputs.cql;
    };

    # PR: https://gitlab.com/twittner/cql-io/-/merge_requests/20
    cql-io = {
      src = inputs.cql-io;
    };

    # missing upstream PR, this will get removed when completing
    # servantification
    #
    # this is currently still used/needed in the proxy service
    wai-predicates = {
      src = inputs.wai-predicates;
    };

    # PR: https://github.com/UnkindPartition/tasty/pull/351
    tasty = {
      src = inputs.tasty;
      packages = {
        tasty-hunit = "hunit";
      };
    };

    # sets the required flag for HTTP request bodies.
    # PR: https://github.com/biocad/servant-openapi3/pull/49
    servant-openapi3 = {
      src = inputs.servant-openapi3;
    };

    # we need HEAD, the latest release is too old
    postie = {
      src = inputs.postie;
    };

    tinylog = {
      src = inputs.tinylog;
    };

    # PR: https://github.com/ocharles/tasty-ant-xml/pull/32
    tasty-ant-xml = {
      src = inputs.tasty-ant-xml;
    };

    text-icu-translit = {
      src = inputs.text-icu-translit;
    };

    # Our fork of 2.0.0. This release hasn't been updated for a while and Nix
    # is bad in coping with Hackage patched revisions and overriding
    # ghc-options. So, we have our fork to gain GHC 9.8 compatibility.
    #
    # N.B. only the listed packages work. If you want to use another:
    # - list it here
    # - patch it on the fork (if required)
    # 
    # Can't currently be removed because amazonka-dynamodb-attributevalue
    # does not exist on hackage
    amazonka = {
      src = inputs.amazonka;
      packages = {
        amazonka = "lib/amazonka";
        amazonka-core = "lib/amazonka-core";
        amazonka-dynamodb = "lib/services/amazonka-dynamodb";
        amazonka-dynamodb-attributevalue = "lib/amazonka-dynamodb-attributevalue";
        amazonka-s3 = "lib/services/amazonka-s3";
        amazonka-sts = "lib/services/amazonka-sts";
        amazonka-sqs = "lib/services/amazonka-sqs";
        amazonka-ses = "lib/services/amazonka-ses";
        amazonka-sns = "lib/services/amazonka-sns";
        amazonka-sso = "lib/services/amazonka-sso";
        amazonka-gen = "gen/";
        amazonka-test = "lib/amazonka-test";
      };
    };

    # PR: https://github.com/tvh/hasql-migration/pull/19
    # and hasql-upgrade, no PR yet.
    hasql-migration = {
      src = inputs.hasql-migration;
    };

    # PR: https://github.com/nikita-volkov/postgresql-connection-string/pull/4
    postgresql-connection-string = {
      src = inputs.postgresql-connection-string;
    };

    # Wire fork with pool acquisition timeout support.
    # Update this to the upstream repo/rev once the PR is merged there.
    hasql-resource-pool = {
      src = inputs.hasql-resource-pool;
    };

    hsaml2 = {
      src = inputs.hsaml2;
    };
  };

  hackagePins = {
    # Pin uri-bytestring: newer parser rejects unescaped Set-Cookie in SSO mobile redirect query, breaking Spar’s URI substitution; stick to 0.3.3.1 for now
    uri-bytestring = {
      version = "0.3.3.1";
      sha256 = "sha256-jgSTBBDcxRQ0tjs0wTyvEpEAkGA7npJKjdXDT81VpT4=";
    };

    hedis = {
      version = "0.16.1";
      sha256 = "sha256-Kx0oOKRcxeemmZ80bMT9ULYxCboLYp3pcabk0ND2bZU=";
    };

    warp = {
      version = "3.4.12";
      sha256 = "sha256-Y9xQ1wBbBtSZ4qw3yTGSYX27qi2uFRDJVtAdmQqRnFQ=";
    };

    jose = {
      version = "0.13";
      sha256 = "sha256-m8Q1jwCyDrlEPbv2cZ/FIv/ey3dPjDVkmppzvi3Zjw4=";
    };

    # Hasql 2
    hasql = {
      version = "2.0.1.0";
      sha256 = "sha256-iA9yNnh+lfRjs4oWrnf1YN7oOrMwj+iANHALxBMq55U=";
    };
    hasql-th = {
      version = "0.5.1.1";
      sha256 = "sha256-OxBj85xsRnJr9jPfWuI2twKXblgIzN6sQtuihxqfDLc=";
    };
    hasql-transaction = {
      version = "1.2.3.1";
      sha256 = "sha256-EteEnSgJB4MXixv/58D2Qo70L/AfZxNGin/pYiIjVhY=";
    };
    pqi = {
      version = "1.1.0.1";
      sha256 = "sha256-y92T7Cry8sGOt/iCHwC4mC2DGCHVQDf+PuHEu4LxA+g=";
    };
    pqi-ffi = {
      version = "1.0.1.0";
      sha256 = "sha256-wZfnWVJwMNG40YS6MAarGIDZ9Nudqup+jncERD1fhmU=";
    };
    pqi-native = {
      version = "1.0.1.12";
      sha256 = "sha256-XAyKKBFJYRj0yXgBEaE3/n4U9OFrkv0TaEwS0nR83vg=";
    };
    pqi-conformance = {
      version = "1.0.12.0";
      sha256 = "sha256-OIkv5xfkg8uzIyWZJhr3T//SyYylP23whOUMksWHBlw=";
    };
    postgresql-syntax = {
      version = "0.5.0.3";
      sha256 = "sha256-KE/s2Nd35Bw8nX2holmWu9qOfPKWPNEhjP4JlsOLdsc=";
    };

    # hs-opentelemetry-* 1.0 (for arbiter, which is upgraded for hasql2)
    hs-opentelemetry-api = {
      version = "1.0.0.0";
      sha256 = "sha256-COhj9Ms1eu1Gt9wTC21oQ37k6vJ9mxlJvYpHtvXff6A=";
    };
    hs-opentelemetry-api-types = {
      version = "1.0.0.0";
      sha256 = "sha256-9ByP41wlV45TMCqbyyVpwejQDi5fsG0+j8bMk8ORLw8=";
    };
    hs-opentelemetry-semantic-conventions = {
      version = "1.40.0.0";
      sha256 = "sha256-7cIC9dTrd5bJjAsiEyyupi1xSZyc17FpjbACnm0p5ik=";
    };
    hs-opentelemetry-propagator-w3c = {
      version = "1.0.0.0";
      sha256 = "sha256-p8d2Tx8bCVRk6hps8k0qAg/L2gdBVoYuLYJbTzTbI3s=";
    };
    hs-opentelemetry-propagator-b3 = {
      version = "1.0.0.0";
      sha256 = "sha256-gsNe818CprXM9l61mLUsdnePxIQChfml9kegmCDoAmw=";
    };
    hs-opentelemetry-propagator-datadog = {
      version = "1.0.0.0";
      sha256 = "sha256-nTXEtira3bktvycZkjDmPZewyMJ1IEEDygLT9OiIFYo=";
    };
    hs-opentelemetry-instrumentation-wai = {
      version = "1.0.0.0";
      sha256 = "sha256-gPU9k2H1MpMEGh0F1Oi5ri8gdsZMCvQBRTnXgDhVAa0=";
    };
    hs-opentelemetry-instrumentation-conduit = {
      version = "1.0.0.0";
      sha256 = "sha256-J4iv0uTsnmntoXOb6tf8CBnKa0KsspomwLN/mJ2ypTA=";
    };
    hs-opentelemetry-exporter-in-memory = {
      version = "1.0.0.0";
      sha256 = "sha256-bJjUHBNMRKhmkqRRnUrAQIDLWpUrox7F418r2QbVQ6o=";
    };
    hs-opentelemetry-exporter-otlp = {
      version = "1.0.0.0";
      sha256 = "sha256-rHgsisH2d45CI9woEDb/j0WnTzllxaE2Mkx5/OmWn0c=";
    };
    hs-opentelemetry-otlp = {
      version = "1.0.0.0";
      sha256 = "sha256-kVuKKi6qRx+oBQclTpUnx20Eqw+CRQk8pT4tkcxt1xo=";
    };
    hs-opentelemetry-utils-exceptions = {
      version = "1.0.0.0";
      sha256 = "sha256-MIvZklqdcfnrbsvoKQAOo2JrL2KSh4Q/Sij7Vx1MHMU=";
    };
    hs-opentelemetry-instrumentation-http-client = {
      version = "1.0.0.0";
      sha256 = "sha256-/+XwCJzMYtmBoHBuDGkmHR8ETKkxpMMtWNNWpbAGPYQ=";
    };
    hs-opentelemetry-sdk = {
      version = "1.0.0.0";
      sha256 = "sha256-kG8gmP8Lr9mPCnJjukCduFI/tADgKCfuelxcQZcXyA8=";
    };
    hs-opentelemetry-propagator-jaeger = {
      version = "1.0.0.0";
      sha256 = "sha256-VL+3YwKbqe0elfZQ0EN7icNS0+pxmtlxlKauPHRqhb8=";
    };
    hs-opentelemetry-propagator-xray = {
      version = "1.0.0.0";
      sha256 = "sha256-Tg7TrCMb8GA+jm+ohMAqMW7othRm/HLEyr9SifGa6qI=";
    };
    hs-opentelemetry-exporter-handle = {
      version = "1.0.0.0";
      sha256 = "sha256-DCoVG0Y2aaMjinOP2GWmew0WmjN96j3/UUzEWxN7Ajs=";
    };

    # singletons for GHC 9.12 (template-haskell 2.23). nixpkgs only has the
    # 9.10 (3.4) and the 9.14 (3.5.1) series.
    th-desugar = {
      version = "1.18";
      sha256 = "sha256-hMqc7D0kYOmFt+a2hz4XL3ktd9N29O7pd+L3UCodEGA=";
    };
    singletons-th = {
      version = "3.5";
      sha256 = "sha256-aXix9kawHnzUZSgLODIQzF2cuBgUCHExNrLwRNOJaV0=";
    };
    singletons-base = {
      version = "3.5";
      sha256 = "sha256-zI3Oh59IadRn8qVSOqz+U4svHGvRM+NwdomBrJhWGkA=";
    };

    # io-classes (for hasql2)
    io-classes = {
      version = "1.11.0.0";
      sha256 = "sha256-xHoFSoTLuaQ4nQQDAaWrfma3457AdSfTb3upDU8Nb3I=";
    };

    # resource-pool (for hasql-resource-pool, which was patched for hasql2)
    resource-pool = {
      version = "0.5.1.0";
      sha256 = "sha256-JWewFLz73E9YqMDbuxhi/YqeK7C9oYFD9tGzU1hWgs8=";
    };

    # crypton 2.x (ML-DSA) and packages that require it
    crypton = {
      version = "2.2.7";
      sha256 = "sha256-KgqN9LgqiJ6CvPTOf4g3OHDnicb/L/WIvok2TguAgL4=";
    };
    crypton-x509 = {
      version = "1.10.3";
      sha256 = "sha256-fgbpNqjalvmaeueSz9GUmga1A8KxS6Mts1NqieEulwE=";
    };
    crypton-x509-validation = {
      version = "1.10.3";
      sha256 = "sha256-iEFN1IT7SMI5Hc+0y41ovDe7Vt9rf32ENarkH4z1fpw=";
    };
    crypton-x509-store = {
      version = "1.10.1";
      sha256 = "sha256-Oo7I3gwtCyw+RFdyvi94ypSRmxMoE41fo1b97QQXgpk=";
    };
    crypton-x509-system = {
      version = "1.10.1";
      sha256 = "sha256-cLbT4UavafT9EIxlJrSvd68OcSm0W7/YvY1ql8ArNBw=";
    };
    tls = {
      version = "2.5.3";
      sha256 = "sha256-D0lh8MT+0rFTehYpFE2DstLZrCKWlETzFh0TBMt86oE=";
    };
    hpke = {
      version = "0.4.0";
      sha256 = "sha256-jIYXGVaSSM4DCiG3Sdu7U6x8+0JsoAcIff0A08FJb7U=";
    };
    ech-config = {
      version = "0.0.2";
      sha256 = "sha256-RQmvE/LDL003DAI473kZEIRd3B0WyGETzgsYPUldEpU=";
    };
    crypto-token = {
      version = "0.2.1";
      sha256 = "sha256-rXuzLI5RChOvbdoayNm0FbvbKj9uWQnCh7m0AaQAlpo=";
    };
    tls-session-manager = {
      version = "0.1.2";
      sha256 = "sha256-y+pbpM06ve5rWIiMDUNo3te6UpeuRuj80MdcsjfvBQI=";
    };
    cryptostore = {
      version = "0.6.0.0";
      sha256 = "sha256-oXjsb7zyZY2kajcQAJ+RdVnoYlL3IIpkLaNQNiA28dQ=";
    };
  };
  # Name -> Source -> Maybe Subpath -> Drv
  mkGitDrv = name: src: subpath:
    let
      subpathArg =
        if subpath == null
        then ""
        else "--subpath='${subpath}'";
    in
    hself.callCabal2nixWithOptions name src "${subpathArg}" { };
  # [[AttrSet]]
  gitPackages = lib.attrsets.mapAttrsToList
    (name: pin:
      let
        packages =
          if pin?packages
          then pin.packages
          else { "${name}" = null; };
      in
      lib.attrsets.mapAttrsToList
        (name: subpath:
          { "${name}" = mkGitDrv name pin.src subpath; }
        )
        packages
    )
    gitPins;
  # AttrSet
  hackagePackages = lib.attrsets.mapAttrs
    (pkg: args:
      hself.callHackageDirect
        {
          ver = args.version;
          sha256 = args.sha256 or "";
          inherit pkg;
        }
        { }
    )
    hackagePins;
in
lib.lists.foldr (a: b: a // b) hackagePackages (lib.lists.flatten gitPackages)
