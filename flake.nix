{
  description = "Optional pinned tool environment for the CogniPilot Modelica library";

  inputs = {
    flake-utils.url = "github:numtide/flake-utils";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    openmodelica.url = "git+https://github.com/jgoppert/OpenModelica?submodules=1&rev=a96aa1a682c463b0fd2d285b486c09a8b7fe496d";
    # Track Rumoca main; flake.lock records the exact revision.
    rumoca.url = "github:CogniPilot/rumoca";
  };

  outputs =
    {
      self,
      flake-utils,
      nixpkgs,
      openmodelica,
      rumoca,
    }:
    flake-utils.lib.eachSystem
      [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ]
      (
        system:
        let
          pkgs = import nixpkgs { inherit system; };
          python = pkgs.python312;
          pythonEnvironment = python.withPackages (packages: [
            packages.matplotlib
            packages.numpy
          ]);
          rumocaCli = rumoca.packages.${system}.rumoca;
          rumocaPythonPackage = rumoca.packages.${system}.rumoca-python;
          rumocaRustToolchain =
            pkgs.lib.findFirst (input: pkgs.lib.hasPrefix "rust-nightly-" (input.name or ""))
              (throw "Rumoca Python package has no Rust toolchain build input")
              (rumocaPythonPackage.nativeBuildInputs or [ ]);

          # Rumoca's native extension embeds its build-time Rust toolchain path,
          # but does not load it at runtime. Removing that false reference keeps
          # CI's compiler-binary cache small and tied to the exact Rumoca pin.
          rumocaPythonRuntime =
            pkgs.runCommand "rumoca-python-runtime-${rumocaPythonPackage.version}"
              {
                nativeBuildInputs = [ pkgs.removeReferencesTo ];
              }
              ''
                cp -a ${rumocaPythonPackage} "$out"
                chmod -R u+w "$out"
                find "$out" -type f -exec \
                  remove-references-to \
                    -t ${rumocaRustToolchain} \
                    -t ${rumocaPythonPackage} \
                    {} +
              '';
          rumocaRuntime = pkgs.symlinkJoin {
            name = "rumoca-runtime-${rumocaCli.version}";
            paths = [
              rumocaCli
              rumocaPythonRuntime
            ];
          };
          openModelicaCli = openmodelica.packages.${system}.default;
          mujocoVersion = "4.0.1";
          mujocoArch = if pkgs.stdenv.hostPlatform.isAarch64 then "aarch64" else "x86_64";
          mujocoHashes = {
            aarch64 = "sha256-4W3A7STTEnm85nS9A7n473XyCdEYm+/me3w7Nml4prM=";
            x86_64 = "sha256-jfEwiykApO1sGHF+u8nWbVOrP+ek2oYKfVsh+UYHKZ0=";
          };
          mujocoSdk = pkgs.stdenvNoCC.mkDerivation {
            pname = "mujoco-native-sdk";
            version = mujocoVersion;
            src = pkgs.fetchurl {
              url = "https://github.com/google-deepmind/mujoco/releases/download/${mujocoVersion}/mujoco-${mujocoVersion}-linux-${mujocoArch}.tar.gz";
              hash = mujocoHashes.${mujocoArch};
            };
            dontBuild = true;
            installPhase = ''
              runHook preInstall
              mkdir -p "$out"
              cp -a include lib "$out/"
              runHook postInstall
            '';
          };
          coalPkgConfig = pkgs.runCommand "coal-pkg-config" { } ''
            mkdir -p "$out/lib/pkgconfig"
            # Coal 3.0.4 prepends a relative prefix to absolute split-output paths.
            sed -e 's|\''${pcfiledir}/../../\(/nix/store/\)|\1|g' \
              -e 's|^Cflags:|Cflags: -I${pkgs.lib.getDev pkgs.boost}/include|' \
              ${pkgs.lib.getDev pkgs.coal}/lib/pkgconfig/coal.pc > "$out/lib/pkgconfig/coal.pc"
          '';

          # Supply MSL 4.1.0 independently of image or per-user library caches.
          # Both runners use the same checksum-pinned, readable release.
          mslArchive = pkgs.fetchurl {
            url = "https://github.com/modelica/ModelicaStandardLibrary/releases/download/v4.1.0/ModelicaStandardLibrary_v4.1.0.zip";
            hash = "sha256-VAnPoXeXxS2GbcnSZ1utwTeLS7+IBm5giZpInLHLii0=";
          };
          mslSource = pkgs.runCommand "modelica-standard-library-4.1.0"
            { nativeBuildInputs = [ pkgs.unzip ]; }
            ''
              mkdir -p "$out"
              unzip -q ${mslArchive} -d "$out"
              chmod -R a+rX "$out"
            '';

          # Python is the orchestration source of truth. Nix only installs that
          # command with pinned compiler paths and its Python dependencies.
          modelicaModelsTools = python.pkgs.buildPythonApplication {
            pname = "modelica-models-tools";
            version = "0.1.0";
            pyproject = true;
            src = self;
            build-system = [ python.pkgs.setuptools ];
            dependencies = with python.pkgs; [
              matplotlib
              numpy
            ];
            doCheck = false;
            makeWrapperArgs = [
              "--set-default"
              "MODELICA_MODELS_MSL"
              "${mslSource}"
              "--set-default"
              "MODELICA_MODELS_CC"
              "${pkgs.stdenv.cc}/bin/cc"
              "--set-default"
              "MODELICA_MODELS_RUMOCA"
              "${rumocaCli}/bin/rumoca"
              "--set-default"
              "MODELICA_MODELS_PYTHON"
              "${pythonEnvironment}/bin/python3"
              "--prefix"
              "PYTHONPATH"
              ":"
              "${rumocaPythonRuntime}/lib/python3.12/site-packages"
            ];
          };

          developmentShell = pkgs.mkShell (
            {
              packages = [
                modelicaModelsTools
                pythonEnvironment
                rumocaCli
                pkgs.docker-client
                pkgs.gitMinimal
              ]
              ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ openModelicaCli ];
              MODELICA_MODELS_RUMOCA = "${rumocaCli}/bin/rumoca";
              MODELICA_MODELS_DOCKER = "${pkgs.docker-client}/bin/docker";
              MODELICA_MODELS_PYTHON = "${pythonEnvironment}/bin/python3";
              MODELICA_MODELS_MSL = "${mslSource}";
              PYTHONPATH = "${rumocaPythonRuntime}/lib/python3.12/site-packages";
            }
            // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
              MODELICA_MODELS_OMC = "${openModelicaCli}/bin/omc";
            }
          );
          benchmarkShell = pkgs.mkShell {
            packages = with pkgs; [
              cargo
              rustc
              pkg-config
              gnumake
              bullet
              coalPkgConfig
              eigen
              octomap
              perf
              binutils
              rumocaCli
              openModelicaCli
            ];
            CARGO_BUILD_JOBS = "2";
            MODELICA_MODELS_OMC = "${openModelicaCli}/bin/omc";
            MODELICA_MODELS_RUMOCA = "${rumocaCli}/bin/rumoca";
            MODELICA_MODELS_MSL = "${mslSource}";
            FMI3_INCLUDE = "${openModelicaCli}/include/omc/c/fmi";
            MUJOCO_DIR = "${mujocoSdk}";
          };
        in
        {
          packages.default = modelicaModelsTools;
          packages.msl = mslSource;
          packages.rumoca-cli = rumocaCli;
          packages.rumoca-python-runtime = rumocaPythonRuntime;
          packages.rumoca-runtime = rumocaRuntime;
          apps.default = {
            type = "app";
            program = "${modelicaModelsTools}/bin/modelica-models";
            meta.description = "Run the cross-platform Modelica repository tools";
          };
          devShells = { default = developmentShell; } // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
            benchmarks = benchmarkShell;
          };
        }
      );
}
