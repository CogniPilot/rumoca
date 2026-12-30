{
  description = "rumoca — a Modelica compiler (crane + fenix reproducible build)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    flake-utils.url = "github:numtide/flake-utils";
    crane.url = "github:ipetkov/crane";
    openmodelica.url = "git+https://github.com/jgoppert/OpenModelica?submodules=1&rev=a96aa1a682c463b0fd2d285b486c09a8b7fe496d";
    fenix = {
      url = "github:nix-community/fenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
      crane,
      openmodelica,
      fenix,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfreePredicate =
            package:
            builtins.elem (nixpkgs.lib.getName package) [
              "cuda_cccl"
              "cuda_cudart"
              "cuda_nvcc"
            ];
        };
        rumocaVersion = (builtins.fromTOML (builtins.readFile ./Cargo.toml)).workspace.package.version;

        # Pin the EXACT toolchain from rust-toolchain.toml (nightly-2026-12-25 +
        # rust-src + wasm32) via fenix, so the Nix build and CI use the same
        # rustc the developers pin. The sha256 is discovered on first build.
        rustChannelSha256 = "sha256-vEtRs3CtAnDRTOzX4LabwjI8y1lYSXo2FUD0Yr2Ifrs=";
        rustToolchain = fenix.packages.${system}.fromToolchainFile {
          file = ./rust-toolchain.toml;
          sha256 = rustChannelSha256;
        };
        # The x86_64 macOS wheel is cross-built on the Apple Silicon runner:
        # the binding targets CPython's stable ABI, so the build needs no
        # x86_64 interpreter, only the x86_64-apple-darwin standard library of
        # the same nightly.
        wheelRustToolchain =
          if system == "aarch64-darwin" then
            fenix.packages.${system}.combine [
              rustToolchain
              (fenix.packages.${system}.targets.x86_64-apple-darwin.fromToolchainName {
                name = (builtins.fromTOML (builtins.readFile ./rust-toolchain.toml)).toolchain.channel;
                sha256 = rustChannelSha256;
              }).rust-std
            ]
          else
            rustToolchain;

        # Kani is deliberately isolated from the ordinary development
        # toolchain.  Its compiler must exactly match the release bundle, while
        # rumoca's default shell remains pinned by rust-toolchain.toml.
        kaniVersion = "0.67.0";
        kaniSupported = system == "x86_64-linux";
        kaniRustToolchain =
          (fenix.packages.${system}.fromToolchainName {
            name = "nightly-2025-11-21";
            sha256 = "sha256-P39FCgpfDT04989+ZTNEdM/k/AE869JKSB4qjatYTSs=";
          }).withComponents
            [
              "rustc"
              "cargo"
              "rust-std"
              "rust-src"
            ];
        kaniCli = pkgs.rustPlatform.buildRustPackage {
          pname = "kani-verifier";
          version = kaniVersion;
          src = pkgs.fetchCrate {
            pname = "kani-verifier";
            version = kaniVersion;
            hash = "sha256-m0khwmHJAiEtICN/f2IE70A2/0JNKwaL3so429YtdOY=";
          };
          cargoHash = "sha256-KAFLA97yi74riDkBO3EJ9Uv6SdVQrJ1wLNJ68Jf9yWk=";
        };
        kaniHome = pkgs.stdenv.mkDerivation {
          pname = "kani-home";
          version = kaniVersion;
          src = pkgs.fetchurl {
            url = "https://github.com/model-checking/kani/releases/download/kani-${kaniVersion}/kani-${kaniVersion}-x86_64-unknown-linux-gnu.tar.gz";
            hash = "sha256-O196/TtRYD7nINt7wbxP5GtaT1022q2ZOcS0xli1GsA=";
          };
          nativeBuildInputs = [ pkgs.autoPatchelfHook ];
          buildInputs = [
            kaniRustToolchain
            pkgs.stdenv.cc.cc.lib
            pkgs.zlib
          ];
          installPhase = ''
            runHook preInstall
            mkdir -p "$out/kani-${kaniVersion}"
            cp -R . "$out/kani-${kaniVersion}/"
            ln -s ${kaniRustToolchain} "$out/kani-${kaniVersion}/toolchain"
            runHook postInstall
          '';
        };
        kani = pkgs.symlinkJoin {
          name = "kani-${kaniVersion}";
          meta = {
            mainProgram = "kani";
            platforms = [ "x86_64-linux" ];
          };
          paths = [
            kaniCli
            kaniHome
            kaniRustToolchain
          ];
          nativeBuildInputs = [ pkgs.makeWrapper ];
          postBuild = ''
            for proxy in kani cargo-kani; do
              wrapProgram "$out/bin/$proxy" \
                --set KANI_HOME "$out" \
                --prefix PATH : "${kaniRustToolchain}/bin"
            done
          '';
        };

        craneLib = (crane.mkLib pkgs).overrideToolchain rustToolchain;
        ciJulia = pkgs.julia_111;
        ciPython = pkgs.python312.withPackages (ps: [
          ps.casadi
          ps.ipython
          (ps.jax.overridePythonAttrs (_: {
            doCheck = false;
          }))
          ps.numpy
          ps.matplotlib
          ps.pandas
          ps.pip
          ps.sympy
          ps.virtualenv
        ]);
        # SymForce is not in nixpkgs. These are the upstream 0.12.0 wheels,
        # pinned by hash; its pip-only `ruff` and `clang-format` pins are
        # replaced by the nixpkgs binaries, so its code formatter still runs.
        symforcePython = pkgs.python312.override {
          packageOverrides = self: super: {
            skymarshal = self.buildPythonPackage rec {
              pname = "skymarshal";
              version = "0.12.0";
              format = "wheel";
              src = pkgs.fetchurl {
                url = "https://files.pythonhosted.org/packages/ed/7f/79f9547adb0642f01a44d651e4d50300cd96e31921af4d1c9ab5db9dc3dc/skymarshal-${version}-py3-none-any.whl";
                hash = "sha256-cn4U51/OjX4d0Fcny3geiOnqLTErcnYWHW2gs8AIxjU=";
              };
              dependencies = with self; [
                argh
                jinja2
                numpy
                ply
              ];
            };
            symforce-sym = self.buildPythonPackage rec {
              pname = "symforce_sym";
              version = "0.12.0";
              format = "wheel";
              src = pkgs.fetchurl {
                url = "https://files.pythonhosted.org/packages/69/eb/3e30c45f6026cd16247a9a3683fc333987904bd8ec7f571a774794a3a660/symforce_sym-${version}-py3-none-any.whl";
                hash = "sha256-3C2uPOGkg7jCQFjZ31qyPB5ZL0lRi+dU0f4N38SCFEk=";
              };
              dependencies = [ self.numpy ];
            };
            symforce = self.buildPythonPackage rec {
              pname = "symforce";
              version = "0.12.0";
              format = "wheel";
              src = pkgs.fetchurl {
                url = "https://files.pythonhosted.org/packages/53/9f/9ea38d637d0ff2f05fc325002ae6dc02963d136e9e239c7bfde62553a877/symforce-${version}-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl";
                hash = "sha256-hri/x28oApvd0e4pVgx2QAzHe8KzUalgPnhK3+U3/98=";
              };
              nativeBuildInputs = [
                pkgs.autoPatchelfHook
                self.pythonRelaxDepsHook
              ];
              buildInputs = [ pkgs.stdenv.cc.cc.lib ];
              pythonRemoveDeps = [
                "ruff"
                "clang-format"
              ];
              dependencies = with self; [
                graphviz
                jinja2
                numpy
                scipy
                skymarshal
                sortedcontainers
                symforce-sym
                sympy
              ];
              makeWrapperArgs = [
                "--prefix PATH : ${
                  pkgs.lib.makeBinPath [
                    pkgs.ruff
                    pkgs.clang-tools
                  ]
                }"
              ];
              pythonImportsCheck = [
                "symforce"
                "symforce.symbolic"
                "sym"
              ];
            };
          };
        };
        # The matched-filter generator comparison: Rumoca against CasADi and
        # SymForce on the same math, measured with the embedded gate's ARM
        # toolchain. The CasADi is the one `ciPython` pins.
        codegenComparisonPython = symforcePython.withPackages (ps: [
          ps.casadi
          ps.numpy
          ps.symforce
          ps.sympy
        ]);
        openModelicaCli = openmodelica.packages.${system}.default;
        mlirCpuTools = pkgs.symlinkJoin {
          name = "rumoca-mlir-cpu-tools-18";
          paths = [
            pkgs.llvmPackages_18.clang
            pkgs.llvmPackages_18.llvm
            pkgs.llvmPackages_18.mlir
          ];
          postBuild = ''
            ln -s "$out/bin/clang" "$out/bin/clang-18"
            ln -s "$out/bin/llc" "$out/bin/llc-18"
            ln -s "$out/bin/mlir-opt" "$out/bin/mlir-opt-18"
            ln -s "$out/bin/mlir-translate" "$out/bin/mlir-translate-18"
          '';
        };

        # Native libs the workspace links against. libudev (systemd) for the
        # gamepad/input crates; clang/libclang for any bindgen-using dep.
        # crane's cleanCargoSource keeps only *.rs + Cargo.*, but several build
        # scripts embed non-Rust assets (jinja/toml templates under
        # crates/*/src/templates, XSD schemas, .mo models). Keep the whole
        # crates/ tree (plus the root manifests + .cargo config), scoped so we
        # never pull in packages/ node_modules or examples/.venv.
        src = pkgs.lib.cleanSourceWith {
          src = ./.;
          filter =
            path: _type:
            let
              rel = pkgs.lib.removePrefix (toString ./. + "/") (toString path);
            in
            pkgs.lib.hasPrefix "crates" rel
            # examples/ holds the .mo models that crate examples `include_str!`
            # (e.g. quadrotor_sil); keep it but drop the Python venv / node deps.
            || (
              pkgs.lib.hasPrefix "examples" rel
              && !(pkgs.lib.hasInfix ".venv" rel)
              && !(pkgs.lib.hasInfix "node_modules" rel)
            )
            # The compiler embeds packages of the Modelica library.
            || pkgs.lib.hasPrefix "modelica/" rel
            || rel == "modelica"
            || pkgs.lib.hasPrefix ".cargo" rel
            || rel == "Cargo.toml"
            || rel == "Cargo.lock"
            || rel == "rust-toolchain.toml";
          name = "rumoca-src";
        };

        commonArgs = {
          inherit src;
          strictDeps = true;

          # cmake builds the bundled libopus of rumoca-lab-codegen's default
          # recordings feature (opusic-sys). Its setup hook only claims an unset
          # configurePhase, and crane always sets one.
          nativeBuildInputs = [
            pkgs.pkg-config
            pkgs.cmake
          ];
          buildInputs = pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.udev ];

          LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
          # The wasm binding crates are cdylibs for wasm32 and the python
          # binding needs a Python interpreter; the reproducible native build
          # targets only the CLI binaries. (CI's wasm/python jobs stay separate.)
          cargoExtraArgs = "--bin rumoca --bin rumoca-lsp";
        };

        # Build the third-party dependency closure once; every package/check
        # below reuses it so a code change never recompiles dependencies.
        cargoArtifacts = craneLib.buildDepsOnly commonArgs;
        mlirCpuTestArgs = builtins.concatStringsSep " " [
          "--package rumoca-exec-mlir"
          "--features required-mlir-cpu"
          "--test suite_mlir"
        ];
        mlirCpuTests =
          assert pkgs.lib.hasInfix ".#checks.x86_64-linux.mlir-cpu" (
            builtins.readFile ./.github/workflows/ci.yml
          );
          craneLib.cargoTest (
            commonArgs
            // {
              inherit cargoArtifacts;
              pname = "rumoca-mlir-cpu-tests";
              cargoExtraArgs = mlirCpuTestArgs;
              cargoTestExtraArgs = "-- cpu::";
              nativeBuildInputs = commonArgs.nativeBuildInputs ++ [ mlirCpuTools ];
              preCheck = ''
                for tool in clang-18 llc-18 mlir-opt-18 mlir-translate-18; do
                  command -v "$tool"
                  "$tool" --version | grep -Eq 'version 18(\.|$)|MLIR 18(\.|$)'
                done
              '';
            }
          );

        rumoca = craneLib.buildPackage (
          commonArgs
          // {
            inherit cargoArtifacts;
            doCheck = false; # tests run in CI, not in the package build
            # A dependency (gamepad/input) links libudev; autoPatchelfHook bakes
            # the store RPATH into the binaries so they run outside a nix shell.
            # libgcc_s (compiler runtime) is pulled from stdenv's cc lib.
            nativeBuildInputs = commonArgs.nativeBuildInputs ++ [ pkgs.autoPatchelfHook ];
            buildInputs = commonArgs.buildInputs ++ [ pkgs.stdenv.cc.cc.lib ];
          }
        );

        # Store-native Python binding used by cross-repository integration
        # builds. This replaces the workspace's mutable venv/wheel-by-mtime
        # staging while retaining Rumoca's pinned fenix toolchain.
        rumocaPython = pkgs.python312Packages.buildPythonPackage {
          pname = "rumoca";
          version = rumocaVersion;
          pyproject = true;
          inherit src;
          sourceRoot = "rumoca-src/crates/rumoca-bind-python";
          cargoRoot = "../..";
          cargoDeps = pkgs.rustPlatform.importCargoLock {
            lockFile = ./Cargo.lock;
            outputHashes."hcdformat-1.0.0" = "sha256-OH2dI9L9hxmSKSt89m5K27lyL263HAQBPxKrKPzBA84=";
          };
          nativeBuildInputs = [
            rustToolchain
            pkgs.pkg-config
            pkgs.rustPlatform.cargoSetupHook
            pkgs.rustPlatform.maturinBuildHook
          ];
          # Parser build scripts refresh generated files inside the Cargo
          # workspace. Nix sources are read-only, so make this derivation's
          # private build copy writable without mutating the checkout.
          postPatch = ''
            chmod -R u+w ../..
          '';
          buildInputs = pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.udev ];
          LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
          CARGO_TARGET_DIR = "target";
          doCheck = false;
          pythonImportsCheck = [ "rumoca" ];
        };

        rumocaPythonEnv = pkgs.python312.withPackages (_: [ rumocaPython ]);

        # Release-mode artifacts for the MSL parity gate, built as one Cargo
        # graph so the shard / merge / ModelicaTest / pinned-library consumers
        # restore them from the CI producer instead of recompiling + re-LTO'ing
        # the workspace. A single
        # derivation keeps rumoca-worker, rumoca-sim-worker, rumoca-msl-tools,
        # the focused profile runner, and the libtest harness in one target
        # directory; separate derivations
        # rebuild the same workspace crates and made rumoca-worker a serial
        # extra build.
        msl-artifacts = craneLib.mkCargoDerivation (
          commonArgs
          // {
            inherit cargoArtifacts;
            pname = "rumoca-msl-artifacts";
            buildPhaseCargoCommand = ''
              cargo build --release \
                -p rumoca-worker \
                -p rumoca-test-msl \
                --features rumoca-test-msl/msl-full-test,rumoca-test-msl/msl-profile-bin \
                --bin rumoca-worker \
                --bin rumoca-sim-worker \
                --bin rumoca-msl-tools \
                --bin rumoca-msl-profile \
                --test msl_tests --message-format=json-render-diagnostics > msl-artifacts.jsonl
            '';
            nativeBuildInputs = commonArgs.nativeBuildInputs ++ [ pkgs.autoPatchelfHook ];
            buildInputs = commonArgs.buildInputs ++ [ pkgs.stdenv.cc.cc.lib ];
            installPhaseCommand = ''
              mkdir -p $out/bin
              bin=$(${pkgs.jq}/bin/jq -er '
                select(.reason == "compiler-artifact" and .target.name == "msl_tests" and
                       (.target.kind | index("test")) and .executable != null)
                | .executable' msl-artifacts.jsonl)
              test -n "$bin" || { echo "msl_tests test binary not found"; exit 1; }
              cp "$bin" $out/bin/msl_tests
              cp target/release/rumoca-worker $out/bin/rumoca-worker
              cp target/release/rumoca-sim-worker $out/bin/rumoca-sim-worker
              cp target/release/rumoca-msl-tools $out/bin/rumoca-msl-tools
              cp target/release/rumoca-msl-profile $out/bin/rumoca-msl-profile
            '';
          }
        );
        commonDevShellArgs = {
          buildInputs = commonArgs.buildInputs;
          shellHook = ''
            export PATH="${rustToolchain}/bin:''${CARGO_HOME:-$HOME/.cargo}/bin:$PATH"
          '';
          LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
          LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath (
            [
              pkgs.stdenv.cc.cc.lib
              pkgs.zlib
            ]
            ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.udev ]
          );
        };
        mkDevShell =
          extraPackages:
          craneLib.devShell (commonDevShellArgs // { packages = [ pkgs.pkg-config ] ++ extraPackages; });
        templateRuntimeShell =
          extraPackages:
          craneLib.devShell (
            commonDevShellArgs
            // {
              packages = [ pkgs.pkg-config ] ++ extraPackages;
              LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath (
                [
                  pkgs.gfortran.cc.lib
                  pkgs.stdenv.cc.cc.lib
                  pkgs.zlib
                ]
                ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.udev ]
              );
            }
          );
        templateWasmShell =
          extraPackages:
          let
            wasiCc = pkgs.pkgsCross.wasi32.stdenv.cc;
          in
          (templateRuntimeShell (
            [
              pkgs.wasm-tools
              pkgs.libxml2
              wasiCc
              pkgs.llvmPackages.lld
            ]
            ++ extraPackages
          )).overrideAttrs
            (old: {
              # The FMI-LS-Wasm target uses the WASI clang and archiver via cc.
              shellHook = (old.shellHook or "") + ''
                export CC_wasm32_wasip2="${wasiCc}/bin/wasm32-unknown-wasi-clang"
                export AR_wasm32_wasip2="${wasiCc}/bin/wasm32-unknown-wasi-ar"
                export NIX_CC_WRAPPER_SUPPRESS_TARGET_WARNING=1
              '';
            });
        wasmShell = mkDevShell [
          pkgs.binaryen
          pkgs.nodejs_22
          pkgs.wasm-pack
        ];
        pythonShell =
          (templateRuntimeShell [
            ciPython
            pkgs.maturin
          ]).overrideAttrs
            (
              _:
              pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
                # Dr.Jit loads LLVM dynamically for the Sionna RT CPU reference.
                DRJIT_LIBLLVM_PATH = "${pkgs.llvmPackages_18.llvm.lib}/lib/libLLVM.so";
              }
            );
        juliaShell = templateRuntimeShell (pkgs.lib.optionals pkgs.stdenv.isLinux [ ciJulia ]);
        modelicaShell = templateRuntimeShell (pkgs.lib.optionals pkgs.stdenv.isLinux [ openModelicaCli ]);
        # The FMI job's Python is a venv holding only FMPy (installed by pip), so the
        # shell needs a bare interpreter: ciPython's packages are not visible in the
        # venv and only made the shell build jax and a TeX distribution (via casadi).
        # OpenModelica is used by the modelica group alone, which has its own shell.
        fmiShell = templateRuntimeShell (
          [
            pkgs.python312
            pkgs.cmake
            pkgs.curl
            pkgs.jre_headless
            pkgs.libxml2
            pkgs.nodejs_22
            pkgs.unzip
          ]
        );
        docsShell = mkDevShell (
          [
            pkgs.binaryen
            pkgs.cmake
            pkgs.mdbook
            pkgs.curl
            pkgs.ffmpeg-headless
            pkgs.nodejs_22
            pkgs.wasm-pack
          ]
          ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.chromium ]
        );
        # The full shell also builds a Modelica world to an FMI-LS-Wasm FMU: the WASI
        # clang and archiver, and wasm-tools, as in ci-template-wasm.
        fullShell = templateWasmShell (
          pkgs.lib.optionals pkgs.stdenv.isLinux [
            ciJulia
            openModelicaCli
            pkgs.xauth
            pkgs.xvfb-run
          ]
          ++ [
            ciPython
            pkgs.binaryen
            pkgs.cargo-expand
            pkgs.cargo-llvm-cov
            pkgs.cargo-nextest
            pkgs.cmake
            pkgs.hyperfine
            pkgs.jq
            pkgs.libxml2
            pkgs.maturin
            pkgs.mdbook
            pkgs.curl
            pkgs.ffmpeg-headless
            pkgs.nodejs_22
            pkgs.ripgrep
            pkgs.wasm-pack
            pkgs.zip
          ]
        );
        # xtask itself is NOT built here: after the light-xtask split it carries no
        # compiler deps and compiles per-job in seconds, so build-once buys nothing.
        # The MSL merge and ModelicaTest jobs run reporting through the
        # compiler-linked `rumoca-msl-tools` bin, so the MSL artifact bundle
        # includes it and those jobs invoke the prebuilt binary instead of
        # recompiling the stack.
      in
      {
        packages = {
          default = rumoca;
          rumoca = rumoca;
          # rumoca already builds `--bin rumoca-lsp`; alias so the LSP gate can
          # `nix build .#rumoca-lsp` and read result/bin/rumoca-lsp.
          rumoca-lsp = rumoca;
          rumoca-python = rumocaPython;
          rumoca-python-env = rumocaPythonEnv;
          msl-artifacts = msl-artifacts;
        }
        // pkgs.lib.optionalAttrs kaniSupported {
          kani = kani;
          kani-cli = kaniCli;
          kani-home = kaniHome;
        }
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          openmodelica-cli = openModelicaCli;
        };

        checks = {
          inherit rumoca;
          python-cargo-deps = rumocaPython.cargoDeps;
          clippy = craneLib.cargoClippy (
            commonArgs
            // {
              inherit cargoArtifacts;
              cargoClippyExtraArgs = "--all-targets -- -D warnings";
            }
          );
          fmt = craneLib.cargoFmt { src = ./.; };
        }
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          mlir-cpu = mlirCpuTests;
          openmodelica-cli = openModelicaCli;
        };

        # Keep the default shell source-independent: it supplies only the
        # pinned Rust/native build environment. Optional runtimes are exposed
        # through named shells, and the packaged compiler remains an explicit
        # `nix build .#rumoca` operation.
        devShells.default = mkDevShell [ ];
        devShells.terrain = mkDevShell [ pkgs.proj ];
        devShells.benchmarks = templateRuntimeShell (
          [ pkgs.git ]
          ++ pkgs.lib.optionals pkgs.stdenv.isLinux [
            pkgs.llvmPackages_18.clang
            pkgs.llvmPackages_18.lld
          ]
        );
        devShells.full = fullShell;
        devShells.wasm = wasmShell;
        devShells.python = pythonShell;
        devShells.julia = juliaShell;
        devShells.modelica = modelicaShell;
        devShells.fmi = fmiShell;
        devShells.docs = docsShell;
        # Python wheel packaging must depend only on the build and smoke-test
        # toolchain.  In particular, it must not inherit optional template
        # runtimes such as JAX, whose platform support is narrower than the
        # wheel matrix (currently excluding x86_64-darwin).
        devShells.ci-python-wheel = craneLib.devShell (
          commonDevShellArgs
          // {
            packages = [
              pkgs.pkg-config
              pkgs.maturin
              pkgs.python312
              pkgs.cmake
              # `zig` lets `maturin build --zig` cross-link the Linux wheels
              # against an older glibc, so they carry a real manylinux platform
              # tag that PyPI accepts instead of a bare `linux_*` tag.
              pkgs.zig
            ];
            shellHook = ''
              export PATH="${wheelRustToolchain}/bin:''${CARGO_HOME:-$HOME/.cargo}/bin:$PATH"
            '';
          }
        );
        # WASM packaging needs the workspace build inputs plus the JavaScript
        # and optimization tools. Keep the interactive shell's Rumoca, OMC,
        # Julia, Python, and documentation closures out of this CI boundary.
        devShells.ci-wasm = wasmShell;
        devShells.${if kaniSupported then "kani" else null} = pkgs.mkShell (
          commonDevShellArgs
          // {
            packages = [
              pkgs.pkg-config
              kani
            ];
            KANI_HOME = kaniHome;
          }
        );
        devShells.${
          if pkgs.stdenv.hostPlatform.system == "x86_64-linux" then "codegen-comparison" else null
        } =
          templateRuntimeShell [
            codegenComparisonPython
            pkgs.clang-tools
            pkgs.gcc-arm-embedded
            pkgs.ruff
            pkgs.time
          ];
        devShells.ci-template-core = templateRuntimeShell [ ];
        devShells.ci-template-cuda =
          (templateRuntimeShell (
            pkgs.lib.optionals pkgs.stdenv.isLinux [
              pkgs.cudaPackages.cuda_cudart
              pkgs.cudaPackages.cuda_nvcc
            ]
          )).overrideAttrs
            (old: {
              shellHook = (old.shellHook or "") + ''
                if [ -r /run/opengl-driver/lib/libcuda.so.1 ]; then
                  export LD_LIBRARY_PATH="/run/opengl-driver/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
                fi
              '';
            });
        devShells.ci-template-fmi = fmiShell;
        devShells.ci-template-modelica = modelicaShell;
        # rumoca-lab-codegen's default recordings feature builds libopus
        # from source with cmake (opusic-sys, bundled); the Pages library job
        # and the /sim runtime checks build it in this shell.
        devShells.ci-template-wasm = templateWasmShell [
          pkgs.cmake
          pkgs.curl
          pkgs.ffmpeg-headless
          pkgs.nodejs_22
        ];
        devShells.ci-microduck-benchmark =
          (templateWasmShell (
            [
              pkgs.curl
              pkgs.git-lfs
              pkgs.nodejs_24
              pkgs.unzip
            ]
            ++ pkgs.lib.optionals pkgs.stdenv.isLinux [ pkgs.chromium ]
          )).overrideAttrs
            (_: {
              PLAYWRIGHT_VERSION = pkgs.playwright-driver.version;
              PLAYWRIGHT_BROWSERS_PATH = pkgs.playwright-driver.selectBrowsers {
                withChromium = false;
                withFirefox = false;
                withWebkit = false;
                withFfmpeg = false;
              };
            });
        devShells.ci-template-python = templateRuntimeShell [ ciPython ];
        # /sim smoke (packages/lab/check-worlds-open.mjs): Node plus Playwright's own
        # Chromium and Firefox, matching the playwright-core pinned in packages/lab.
        devShells.${if pkgs.stdenv.isLinux then "ci-sim-smoke" else null} = pkgs.mkShell {
          packages = [ pkgs.nodejs_24 ];
          PLAYWRIGHT_VERSION = pkgs.playwright-driver.version;
          PLAYWRIGHT_BROWSERS_PATH = pkgs.playwright-driver.browsers;
        };
        devShells.ci-template-julia = juliaShell;
      }
    );
}
