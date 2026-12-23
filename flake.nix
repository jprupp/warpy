{
  description = "warpy built with Nix, for its tests and documentation";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
    # TEMPORARY: bytewise, whose Data.Bytewise.Json is the JSON of warpy, until
    # it is on Hackage (see stack.yaml)
    bytewise = {
      url = "git+file:///home/jprupp/.cache/haskoin-work/bytewise-json?rev=435457bc63c41fdc0502aa16b69619c25b2ce950";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, tools, bytewise }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "warpy";
    root = ./.;
    library = [ ./src ];
    tests = [ ./test ];
    perSystem = pkgs: {
      # our own library, not yet in nixpkgs
      overlay = final: prev: {
        bytewise = final.callCabal2nix "bytewise" bytewise { };
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
