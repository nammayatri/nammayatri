{ inputs, ... }:
{
  imports = [
    ./nix/debug.nix
    ./nix/docker.nix
    ./nix/scripts.nix
    ./nix/run-mobility-stack.nix
    ./nix/arion-configuration.nix
    ./nix/osrm.nix
    ./nix/db-manager.nix
    ./load-test
  ];
  perSystem = { config, self', pkgs, lib, system, ... }:
    let
      # Packages to exclude from CI builds (not needed for production deployment)
      ciExcludedPackages = [
        "sdk-event-pipeline"
        "alchemist"
        "arion"
        "load-test-dev"
        "load-test-prepare"
        "osrm-server"
        "osrm-data"
        "run-mobility-stack-dev"
        "run-mobility-stack-dev-on-available-ports"
        "run-mobility-stack-nix"
      ];
      # Apps to exclude from CI builds (devour-flake via om ci run)
      ciExcludedApps = [
        "sdk-event-pipeline-exe"
        "trace"
        "alchemist-generator-exe"
      ];
      cacConfig = p: p.overrideAttrs (oa: {
        inherit (config.haskellProjects.default.outputs.finalPackages) cac_client;
        preBuild = ''
          export ${if pkgs.stdenv.isLinux then "LD_LIBRARY_PATH" else "DYLD_LIBRARY_PATH"}="$cac_client/lib";
        '';
        nativeBuildInputs = (oa.nativeBuildInputs or [ ]) ++ [ pkgs.makeWrapper ];
        postFixup = (oa.postFixup or "") + ''
          if [-d $bin/bin/* ]; then
            wrapProgram $bin/bin/* \
              --set ${if pkgs.stdenv.isLinux then "LD_LIBRARY_PATH" else "DYLD_LIBRARY_PATH"} "$cac_client/lib"
          fi
        '';
      });
      gtfstidy = with pkgs; buildGoModule rec {
        pname = "gtfstidy";
        version = "deceaaaea84c61392642bff40468ba79ef2fc9dc";
        src = pkgs.fetchFromGitHub {
          owner = "patrickbr";
          repo = "gtfstidy";
          rev = "${version}";
          hash = "sha256-PsGENVqSelmpXkVtMy9MdJALFAv2mTW7A11QzuZ/E8w=";
        };

        # Apply the locally generated patch
        patches = [ ./gtfstidy/fix-go-mod.patch ];

        doCheck = false;
        vendorHash = "sha256-TH8oCyZ5ZThKwwraa/qgr0Jf4kQNOz2PZxvv1dn/yVA=";

        meta = {
          description = "A tool for checking, sanitizing and minimizing GTFS feeds";
          homepage = "https://github.com/patrickbr/gtfstidy";
          license = lib.licenses.gpl2;
          maintainers = with lib.maintainers; [ patrickbr ];
        };
      };
      localBuild = builtins.getEnv "NIX_LOCAL_BUILD" != "";
      # The upstream haskell-cac flake builds its Rust `cac_client` with
      # `pkgs.darwin.apple_sdk.frameworks.{Security,SystemConfiguration}`.
      # Those legacy framework stubs throw on evaluation in nixpkgs >= 25.11
      # (see <https://nixos.org/manual/nixpkgs/stable/#sec-darwin-legacy-frameworks>);
      # the frameworks now ship with the default Apple SDK, so simply dropping
      # them is the documented migration. We cannot change the input itself, so
      # rebuild both the package and its crane deps-only artifact with a
      # framework-free buildInputs list. Linux never evaluates the stubs
      # (`lib.optionals` is lazy), so it keeps the upstream derivation as-is.
      cacClient =
        let
          upstream = inputs.haskell-cac.packages.${system}.cac_client;
          withoutFrameworks = drv: drv.overrideAttrs (_: {
            buildInputs = [ pkgs.fixDarwinDylibNames pkgs.libiconv pkgs.openssl ];
          });
        in
        if pkgs.stdenv.isDarwin
        then
          (withoutFrameworks upstream).overrideAttrs
            (old: {
              cargoArtifacts = withoutFrameworks old.cargoArtifacts;
            })
        else upstream;
    in
    {
      pre-commit.settings.imports = [
        ./nix/pre-commit.nix
      ];
      pre-commit.settings.hooks.treefmt.enable = lib.mkForce true;
      treefmt.config.settings.formatter.ormolu.excludes = [
        "vira.hs"
      ];

      haskellProjects.default = {
        projectRoot = ./.;
        imports = [
          inputs.beckn-gateway.haskellFlakeProjectModules.output
          # inputs.namma-dsl.haskellFlakeProjectModules.output
          inputs.haskell-cac.haskellFlakeProjectModules.output
        ];
        # "packages" and "apps" are excluded from autoWire so we can filter out
        # ciExcludedPackages from the flake's top-level outputs (used by devour-flake in om ci run).
        autoWire = [ "checks" ];
        devShell.tools = _: {
          inherit (self'.packages)
            arion;
        };
        # NOTE: aarch64-linux builds are currently experiencing an assembly error:
        # "/build/ghc612_0/ghc_329.s:160652:0: error: conditional branch out of range"
        # This is a known issue with GHC's code generation on ARM architectures.
        # Temporary fix: Optimization level has been reduced for ARM Linux builds.
        # TODO: Monitor does this optimization cause any perf issue
        defaults.settings.defined = {
          extraConfigureFlags =
            (lib.optional (system == "aarch64-linux") "--ghc-options=-O1")
            ++ (lib.optionals localBuild [
              "--ghc-options=-O0"
              "--ghc-options=-funfolding-use-threshold20"
              "--ghc-options=-fno-cse"
              "--ghc-options=-fmax-simplifier-iterations1"
              "--ghc-options=-fno-specialise-aggressively"
            ]);
        };
        packages = {
          streamly.source = "0.10.1";
          unicode-data.source = "0.3.1";
          zip-archive.source = inputs.zip-archive-hs;
          namma-dsl.source = inputs.namma-dsl + /lib/namma-dsl;
          json-logic-hs.source = inputs.json-logic-hs;
          google-cloud-pubsub.source = inputs.google-cloud-haskell + /lib/google-cloud-pubsub;
          google-cloud-common.source = inputs.google-cloud-haskell + /lib/google-cloud-common;
        };
        settings = {
          alchemist.custom = cacConfig;
          rider-app.custom = cacConfig;
          rider-app-drainer.custom = cacConfig;
          dynamic-offer-driver-app.custom = cacConfig;
          producer.custom = cacConfig;
          dynamic-offer-driver-drainer.custom = cacConfig;
          lib-dashboard.custom = cacConfig;
          kafka-consumers.custom = cacConfig;
          driver-offer-allocator.custom = cacConfig;
          namma-dsl.libraryProfiling = false;
          # Overrides the definition from inputs.haskell-cac.haskellFlakeProjectModules.output
          cac_client.custom = lib.mkForce (_: cacClient);
          location-updates.check = false;
          singletons-th.jailbreak = true;
          singletons-base = {
            jailbreak = true;
            check = false;
          };
          # Cocoa used to be added here on Darwin via the legacy
          # `darwin.apple_sdk.frameworks` stubs, which now throw; the default
          # Apple SDK already provides it.
          streamly.jailbreak = true;
          base32.jailbreak = true;
          cryptostore.check = false;
          cryptostore.jailbreak = true;
          tls.check = false;
          # store-0.7.20's test suite references `CTimer`, which base-4.19
          # (GHC 9.8) dropped from Foreign.C.Types; the library itself builds.
          store.check = false;
          # Test suite shells out to `which` / infozip; not on PATH in darwin Nix sandbox.
          zip-archive.check = false;
          google-cloud-pubsub.check = false;
          google-cloud-common.check = false;
          unicode-data.jailbreak = true;
          rust-docs.broken = false;
          unicode-data.check = false;
        };
      };

      packages =
        let
          # Manually wire haskell packages, excluding ciExcludedPackages.
          # This ensures devour-flake (via om ci run) does not build them.
          allHaskellPackages = config.haskellProjects.default.outputs.packages;
          filteredHaskellPackages = lib.mapAttrs
            (_: p: p.package)
            (lib.filterAttrs
              (name: _: !(builtins.elem name ciExcludedPackages))
              allHaskellPackages);

          localCabalPackages = builtins.map
            (p: if p.exes != { } then lib.getBin p.package else null)
            (lib.filter
              (p: !(builtins.elem p.package.pname ciExcludedPackages))
              (lib.attrValues allHaskellPackages));
        in
        filteredHaskellPackages // {
          # The final nammayatri package containing the various executables and
          # configuration files.
          nammayatri = pkgs.symlinkJoin {
            name = "nammayatri";
            paths = localCabalPackages;
            postBuild = ''
              # Prepare /opt/app layout for Docker image.
              # Rationale: Our k8s deployment config is hardcoded to look for exes
              # under /opt/app.
              mkdir -p $out/opt/app
              for f in `${lib.getExe pkgs.fd} . $out/bin/`; do
                ln -s $f $out/opt/app/
              done
              cp -r ${./dhall-configs} $out/opt/app/dhall-configs
              cp -r ${./swagger} $out/opt/app/swagger
            '';
          };
        };

      apps =
        let
          allHaskellApps = config.haskellProjects.default.outputs.apps;
        in
        lib.filterAttrs (name: _: !(builtins.elem name ciExcludedApps)) allHaskellApps;

      devShells.backend = pkgs.mkShell {
        name = builtins.traceVerbose "devShells.backend" "ny-backend";
        meta.description = "Backend development environment for nammayatri";
        packages = with pkgs; [
          git
          redis # redis-cli is used in scripts.nix
          openssh # sftp binary for SFTP upload support
          sshpass # For password-based SFTP authentication
          jq
          gdal
          postgresqlPackages.postgis
          zbar
          qrencode # QR-code PNG generation for invoice documents (Utils.QRCode.Encoder)
          newman
          config.mission-control.wrapper
          gtfstidy
          (python3.withPackages (ps: with ps; [ psycopg2 boto3 python-dotenv requests rich websockets ]))
        ] ++ [
          # The stack runners are part of the shell's closure on purpose: a
          # process-compose package is a *separate* derivation, so without this
          # `nix develop` fetches only the shell's own tools and the whole
          # service closure (postgres, kafka, clickhouse, caddy, metabase,
          # osrm, the db-manager npm packages, …) downloads later, on the first
          # `, run-mobility-stack-dev`. Listing them here moves that download to
          # shell-entry time, so starting the stack is offline-fast.
          self'.packages.run-mobility-stack-dev
          self'.packages.run-mobility-stack-dev-on-available-ports
        ] ++ (lib.optionals pkgs.stdenv.isLinux [
          pkgs.wkhtmltopdf
        ]) ++ (lib.optionals pkgs.stdenv.isDarwin [
          (pkgs.callPackage ./nix/wkhtmltopdf-darwin.nix { })
        ]);
        # cf. https://haskell.flake.page/devshell#composing-devshells
        inputsFrom = [
          config.pre-commit.devShell
          config.haskellProjects.default.outputs.devShell
          config.flake-root.devShell
          # NOTE: deliberately *not* `inputs.haskell-cac.devShells.${system}.haskell-cac`:
          # that shell is built against upstream's unpatched `cac_client` (see
          # `cacClient` above) and would re-introduce the darwin.apple_sdk
          # evaluation failure. haskell-cac's Haskell deps already come from our
          # own haskellProjects (via haskellFlakeProjectModules.output); the only
          # other thing that shell did was export LIBRARY_PATH, done below.
        ];
        shellHook = ''
          export LIBRARY_PATH="${config.haskellProjects.default.outputs.finalPackages.cac_client}/lib"
          export DYLD_LIBRARY_PATH="${config.haskellProjects.default.outputs.finalPackages.cac_client}/lib"
          # Default stack limit (8 MB) is too small for linking rider-app-exe
          # and dynamic-offer-driver-app-exe — ld recurses the symbol table and
          # segfaults. Bump soft stack to the hard max so the exe link succeeds
          # reliably. On macOS the hard max is ~65520 KB; on Linux it is
          # "unlimited", in which case we set soft to unlimited too.
          _ny_hard_stack=$(ulimit -Hs 2>/dev/null)
          if [ "$_ny_hard_stack" = "unlimited" ]; then
            ulimit -s unlimited 2>/dev/null || true
          elif [ -n "$_ny_hard_stack" ]; then
            ulimit -s "$_ny_hard_stack" 2>/dev/null || true
            ulimit -n "$_ny_hard_stack" 2>/dev/null || true
          fi
          unset _ny_hard_stack
        '';
      };
    };
}
