{
  description = "Advent of Code in Clojure";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAll = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});
    in {
      devShells = forAll (pkgs:
        let jdk = pkgs.jdk21; in {
          default = pkgs.mkShell {
            packages = [
              jdk
              (pkgs.clojure.override { inherit jdk; })
              pkgs.clojure-lsp
              pkgs.clj-kondo
              pkgs.cljfmt
              pkgs.babashka
            ];
            JAVA_HOME = jdk.home;
          };
        });
    };
}
