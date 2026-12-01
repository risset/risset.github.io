{
  description = "Hugo blog authored in Org mode (ox-hugo)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs =
    {
      self,
      nixpkgs,
      ...
    }:
    let
      forAllSystems = nixpkgs.lib.genAttrs [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      emacsWithOxHugo = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        (pkgs.emacsPackagesFor pkgs.emacs-nox).withPackages (epkgs: [ epkgs.ox-hugo ])
      );
    in
    {
      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              go
              hugo
              git
              just
              emacsWithOxHugo.${system}
              self.packages.${system}.ox-hugo-export
            ];
          };
        }
      );

      packages = forAllSystems (system: {
        ox-hugo-export = nixpkgs.legacyPackages.${system}.writeShellApplication {
          name = "ox-hugo-export";
          runtimeInputs = [ emacsWithOxHugo.${system} ];
          text = ''
            exec emacs --batch --load ${./scripts/ox-hugo-export.el}
          '';
        };
      });

      apps = forAllSystems (system: {
        export = {
          type = "app";
          program = "${self.packages.${system}.ox-hugo-export}/bin/ox-hugo-export";
        };
      });

      formatter = forAllSystems (system: nixpkgs.legacyPackages.${system}.nixfmt-rfc-style);
    };
}
