{
  description = "A working ST36 mechanical watch in Elm and CAD";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forEachSystem =
        f:
        lib.genAttrs systems (
          system:
          let
            pkgs = nixpkgs.legacyPackages.${system};
            elmCache = import ./nix/elm-cache.nix { inherit pkgs; };
          in
          f {
            inherit pkgs system elmCache;
            nodejs = pkgs.nodejs_22;
            tools = with pkgs.elmPackages; [
              elm
              elm-test
              elm-format
            ];
            seed = ''
              mkdir -p "$ELM_HOME"
              cp -R ${elmCache}/. "$ELM_HOME/"
              chmod -R u+w "$ELM_HOME"
            '';
          }
        );
    in
    {
      packages = forEachSystem (
        {
          pkgs,
          nodejs,
          tools,
          seed,
          ...
        }:
        {
          default = pkgs.buildNpmPackage {
            pname = "st36";
            version = (lib.importJSON ./package.json).version;
            inherit nodejs;
            src = lib.fileset.toSource {
              root = ./.;
              fileset = lib.fileset.unions [
                ./elm.json
                ./index.html
                ./package.json
                ./package-lock.json
                ./cad
                ./src
                ./tests
                ./public/cad-nominal.json
                ./public/cad-nominal.bin
                ./public/cad-nominal.brep
                ./public/mark.svg
                ./public/share.jpg
                ./public/overlays
              ];
            };
            npmDepsHash = "sha256-8P02dErRtGmmFR9W03vy9D9SDeo0X4Ml3ZAH0qpRtj4=";
            nativeBuildInputs = tools;
            preBuild = ''
              export ELM_HOME="$TMPDIR/elm-home"
              ${seed}
            '';
            doCheck = true;
            checkPhase = ''
              runHook preCheck
              elm-format --validate src tests
              npm run format:check
              npm test
              runHook postCheck
            '';
            installPhase = ''
              runHook preInstall
              cp -R dist/site "$out"
              runHook postInstall
            '';
          };
        }
      );
      checks = forEachSystem ({ system, ... }: { inherit (self.packages.${system}) default; });
      devShells = forEachSystem (
        {
          pkgs,
          nodejs,
          tools,
          elmCache,
          seed,
          ...
        }:
        {
          default = pkgs.mkShell {
            packages = tools ++ [
              nodejs
              pkgs.nixfmt
              pkgs.prefetch-npm-deps
            ];
            shellHook = ''
              export ELM_HOME="$PWD/elm-stuff/nix-${builtins.baseNameOf elmCache}"
              if [ ! -f "$ELM_HOME/.seeded" ]; then
                ${seed}
                touch "$ELM_HOME/.seeded"
              fi
            '';
          };
        }
      );
      formatter = forEachSystem ({ pkgs, ... }: pkgs.nixfmt);
    };
}
