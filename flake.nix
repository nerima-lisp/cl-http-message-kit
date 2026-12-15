{
  description = "HTTP message values, HTTP/1 wire codecs, and HTTP/2/3 framing and header compression.";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    orgsite = {
      url = "github:nerima-lisp/orgsite/v0.1.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    cl-weave = {
      url = "github:nerima-lisp/cl-weave/v1.7.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    cl-hpack-codec-kit = {
      url = "github:nerima-lisp/cl-hpack-codec-kit/v1.1.2";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.cl-weave.follows = "cl-weave";
    };

    paredit-cli = {
      url = "github:nerima-lisp/paredit-cli/v1.7.5";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      cl-weave,
      orgsite,
      cl-hpack-codec-kit,
      paredit-cli,
      ...
    }:
    let
      systems = [
        "aarch64-darwin"
        "x86_64-linux"
      ];
      forEachSystem =
        function:
        nixpkgs.lib.genAttrs systems (system: function system (import nixpkgs { inherit system; }));
      testProgram =
        system: pkgs:
        pkgs.writeShellApplication {
          name = "cl-http-message-kit-test";
          runtimeInputs = [
            cl-weave.packages.${system}.default
            cl-hpack-codec-kit.packages.${system}.default
            pkgs.coreutils
          ];
          text = ''
            export HOME="$TMPDIR"
            export CL_SOURCE_REGISTRY="$PWD//:${
              cl-hpack-codec-kit.packages.${system}.default
            }/share/common-lisp/source//"
            exec timeout --signal=TERM --kill-after=10s 120s \
              cl-weave run \
              --load "$PWD/cl-http-message-kit.asd" \
              cl-http-message-kit/test \
              --reporter spec \
              --fail-with-no-tests \
              --test-timeout-ms 30000 \
              --max-workers 1
          '';
        };
      testSource = builtins.path {
        path = ./.;
        name = "cl-http-message-kit-test-source";
      };
    in
    {
      formatter = forEachSystem (system: pkgs: pkgs.nixfmt-tree);

      # The source tree, installed where an ASDF source registry expects to
      # find it. A consumer adds "${cl-http-message-kit}/share/common-lisp/source//"
      # to CL_SOURCE_REGISTRY; there is nothing to compile ahead of time.
      packages = forEachSystem (
        system: pkgs: {
          default = pkgs.stdenvNoCC.mkDerivation {
            pname = "cl-http-message-kit";
            version = "2.0.1";
            src = builtins.path {
              path = ./.;
              name = "cl-http-message-kit-source";
            };
            dontBuild = true;
            installPhase = ''
              runHook preInstall
              target="$out/share/common-lisp/source/cl-http-message-kit"
              mkdir -p "$target"
              cp -r cl-http-message-kit.asd src t test-support "$target"/
              ln -s "${
                cl-hpack-codec-kit.packages.${system}.default
              }/share/common-lisp/source/cl-hpack-codec-kit" \
                "$out/share/common-lisp/source/cl-hpack-codec-kit"
              runHook postInstall
            '';
            meta = {
              description = "HTTP message values, HTTP/1 wire codecs, and HTTP/2/3 framing and header compression";
              license = pkgs.lib.licenses.mit;
            };
          };
        }
      );

      checks = forEachSystem (
        system: pkgs:
        let
          testRunner = testProgram system pkgs;
        in
        rec {
          default = test;
          docs = pkgs.runCommand "cl-http-message-kit-docs" {
            nativeBuildInputs = [ orgsite.packages.${system}.default ];
          } ''
            orgsite build ${./docs} "$out"
          '';
          test =
            pkgs.runCommand "cl-http-message-kit-test-check"
              {
                src = testSource;
              }
              ''
                set -e
                cp -r "$src"/. .
                chmod -R u+w .
                ${testRunner}/bin/cl-http-message-kit-test
                mkdir -p "$out"
              '';
        }
      );

      devShells = forEachSystem (
        system: pkgs: {
          default = pkgs.mkShell {
            packages = [
              cl-weave.packages.${system}.default
              cl-hpack-codec-kit.packages.${system}.default
              paredit-cli.packages.${system}.default
              pkgs.sbcl
              pkgs.coreutils
              pkgs.perl
            ];
            shellHook = ''
              export CL_SOURCE_REGISTRY="$PWD//:${
                cl-hpack-codec-kit.packages.${system}.default
              }/share/common-lisp/source//:${cl-weave.packages.${system}.default}/share/common-lisp/source//"
            '';
          };
        }
      );

      apps = forEachSystem (
        system: pkgs:
        let
          clWeave = cl-weave.packages.${system}.default;
          test = testProgram system pkgs;
          coverage = pkgs.writeShellApplication {
            name = "cl-http-message-kit-coverage";
            runtimeInputs = [
              clWeave
              cl-hpack-codec-kit.packages.${system}.default
              pkgs.coreutils
            ];
            text = ''
              export CL_SOURCE_REGISTRY="$PWD//:${
                cl-hpack-codec-kit.packages.${system}.default
              }/share/common-lisp/source//"
              exec timeout --signal=TERM --kill-after=10s 300s \
                cl-weave run \
                --load "$PWD/cl-http-message-kit.asd" \
                cl-http-message-kit/test \
                --reporter spec \
                --fail-with-no-tests \
                --test-timeout-ms 30000 \
                --max-workers 1 \
                --coverage \
                --coverage-output cl-http-message-kit.coverage \
                --coverage-report-directory cl-http-message-kit-coverage-report \
                --coverage-system cl-http-message-kit \
                --coverage-exclude src/package.lisp \
                --coverage-exclude src/conditions.lisp \
                --coverage-exclude src/model-declarations.lisp \
                --coverage-exclude src/defaults.lisp \
                --coverage-exclude src/status-registry.lisp \
                --coverage-exclude src/header-data.lisp \
                --coverage-min-expression 100 \
                --coverage-min-branch 100
            '';
          };
        in
        {
          default = {
            type = "app";
            program = "${test}/bin/cl-http-message-kit-test";
            meta = {
              description = "Run the cl-http-message-kit test suite.";
            };
          };
          test = {
            type = "app";
            program = "${test}/bin/cl-http-message-kit-test";
            meta = {
              description = "Run the cl-http-message-kit test suite.";
            };
          };
          coverage = {
            type = "app";
            program = "${coverage}/bin/cl-http-message-kit-coverage";
            meta = {
              description = "Run cl-http-message-kit with coverage gates.";
            };
          };
        }
      );
    };
}
