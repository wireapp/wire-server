self: super: {

  zauth = self.callPackage ./pkgs/zauth { };
  mls-test-cli = self.callPackage ./pkgs/mls-test-cli { };

  # Named like this so cabal2nix can find it
  rusty_jwt_tools_ffi = self.callPackage ./pkgs/rusty_jwt_tools_ffi { };

  nginxModules = super.nginxModules // {
    zauth = self.mkNginxPlugin {
      pname = "zauth";
      version = "0";
      src = ../services/nginz/third_party/nginx-zauth-module;
      nativeBuildInputs = [ self.pkg-config ];
      buildInputs = [ self.zauth.lib ];
      meta = {
        license = [ self.lib.licenses.agpl3Only ];
      };
    };
  };

  nginz = super.nginx.override ({
    modules = [
      # nixpkgs builds vts as a dynamic module, which would need a load_module
      # directive in the nginz config. Keep compiling it in.
      (self.nginxModules.vts.overrideAttrs (old: {
        passthru = old.passthru // { dynamic = false; };
      }))
      self.nginxModules.moreheaders
      self.nginxModules.zauth
    ];
  } // self.lib.optionalAttrs self.stdenv.hostPlatform.isDarwin {
    # The zauth nginx module uses GCC nested functions, which are not
    # supported by Clang (the default compiler on macOS). Use gccStdenv
    # to ensure GCC is used for the build.
    stdenv = self.gccStdenv;
  });

  rabbitmqadmin = super.callPackage ./pkgs/rabbitmqadmin { };

  # Disable hlint in HLS to get around this bug:
  # https://github.com/haskell/haskell-language-server/issues/4674
  haskell = super.haskell // {
    packages = super.haskell.packages // {
      ghc912 = super.haskell.packages.ghc912.override {
        overrides = hfinal: hprev: {
          haskell-language-server = self.haskell.lib.disableCabalFlag hprev.haskell-language-server "hlint";
        };
      };
    };
  };
}
