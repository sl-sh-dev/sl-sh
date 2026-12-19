{
  description = "Slosh - A Rust-based shell with Lisp VM";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    rust-overlay.url = "github:oxalica/rust-overlay";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, rust-overlay, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        overlays = [ (import rust-overlay) ];
        pkgs = import nixpkgs {
          inherit system overlays;
        };

        rustToolchain = pkgs.rust-bin.stable.latest.default.override {
          extensions = [ "rust-src" ];
        };
      in
      {
        packages = {
          default = self.packages.${system}.slosh;

          slosh = pkgs.rustPlatform.buildRustPackage {
            pname = "slosh";
            version = "0.13.2";

            src = ./.;

            cargoLock = {
              lockFile = ./Cargo.lock;
              outputHashes = {
                "sl-console-0.11.0" = "sha256-v6LXWYhbypepjQ6c+ytsCBYpaiPPOYMDykboz1vFNWI=";
                "sl-liner-0.8.0" = "sha256-uTd5KnwaeNtQT+oIf6AA2ClVUFCuqG9629NVEJucWDI=";
              };
            };

            nativeBuildInputs = with pkgs; [
              rustToolchain
              pkg-config
            ];

            buildInputs = with pkgs; [
              openssl
            ];

            cargoBuildFlags = [ "-p" "slosh" ];

            # The tests run commands through the shell (cat, grep, awk, ps, perl...), and the
            # sandbox's build PATH has none of them: give the test phase a PATH of its own.
            # (ps and the kill binary the runner falls back on are Linux-only; where a case
            # needs them and they are not, the case is skipped: see sh-spec's `## requires:`.)
            checkPhase = ''
              export HOME=$TMPDIR
              # No default slshrc: slosh writes one when ~/.config/slosh/init.slosh is
              # missing, and it sets PATH to /bin:/usr/bin:... -- paths the sandbox doesn't
              # have -- overwriting the test PATH below.  An empty one keeps the PATH.
              mkdir -p "$HOME/.config/slosh"
              touch "$HOME/.config/slosh/init.slosh"
              export PATH=${pkgs.lib.makeBinPath ((with pkgs; [
                bash
                coreutils
                gnugrep
                gnused
                gawk
                findutils
                diffutils
                perl
              ]) ++ pkgs.lib.optionals pkgs.stdenv.isLinux [
                pkgs.procps
                pkgs.util-linux
              ])}:$PATH
              cargo test --workspace
            '';

            # Copy lisp files to the output
            postInstall = ''
              mkdir -p $out/share/slosh
              cp -r lisp $out/share/slosh/
            '';

            meta = with pkgs.lib; {
              description = "A register-based virtual machine shell with Lisp syntax";
              homepage = "https://github.com/sl-sh-dev/slosh";
              license = licenses.mit;
              maintainers = [];
              mainProgram = "slosh";
            };
          };
        };

        devShells.default = pkgs.mkShell {
          buildInputs = with pkgs; [
            rustToolchain
            pkg-config
            openssl
          ];

          shellHook = ''
            echo "Slosh development environment"
            echo "Run 'cargo run --bin slosh' to build the project and run the shell in debug mode."
          '';
        };

        apps.default = {
          type = "app";
          program = "${self.packages.${system}.slosh}/bin/slosh";
        };
      });
}
