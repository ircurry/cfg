#  .   .         .
#  |\  |        _|_
#  | \ | .-.  .-.|  .  . .--..--. .-.
#  |  \|(   )(   |  |  | |   |  |(.-'
#  '   ' `-'  `-'`-'`--`-'   '  `-`--'

{
  description = "Nixos config flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    # nixpkgs.url = "github:nixos/nixpkgs/nixos-23.11";
    # nixpkgs-waybar.url = "github:nixos/nixpkgs/fc432219ea741efce59912cfb2a51ad9820c291d";
    # nixpkgs-yt-dlp.url = "github:nixos/nixpkgs/7302c51794fffd3dc1840a68b6c0b04668d77342";
    nixpkgs-freetube.url = "github:nixos/nixpkgs/05e58b420e68117c2673c2db979624b7cdaed3b0";
    nixpkgs-hyprland.url = "github:nixos/nixpkgs/630f07d6e0b98bcff2829a0d565df94d5bd7fd36";

    nh = {
      url = "github:nix-community/nh";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    firefox-addons = {
      url = "gitlab:rycee/nur-expressions?dir=pkgs/firefox-addons";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    arkenfox = {
      url = "github:dwarfmaster/arkenfox-nixos";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-overlay = {
      url = "github:nix-community/emacs-overlay/1e02d4f3419e00e067cf5fa9b3e27f2049a751e8";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    dfh = {
      url = "github:ircurry/dfh";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nocturne-tools = {
      url = "github:ircurry/nocturne-tools";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    niri = {
      url = "github:sodiboo/niri-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };

  };

  outputs =
    { nixpkgs, self, ... }@inputs:
    let
      # ===Nixpkgs Lib===
      inherit (nixpkgs) lib;

      # ===Dealing with System===
      forSystem = function: system: function nixpkgs.legacyPackages.${system};

      systems = [ "x86_64-linux" ];

      forAllSystems = function: lib.genAttrs systems (forSystem function);

      # ===My Library===
      mylib = import ./lib {
        inherit nixpkgs lib;
      };

      # ===Common Attributes===
      commonAttrs = {
        inherit
          inputs
          mylib
          nixpkgs
          lib
          self
          ;
      };
    in
    {
      # ===NixOS Configurations===
      nixosConfigurations = import ./hosts commonAttrs;

      # ===My Library Exported===
      lib = mylib;

      # ===Packages===
      packages = forAllSystems (pkgs: (import ./packages { inherit pkgs inputs mylib; }));

      # ===Development Enviornment===
      devShells = forAllSystems (pkgs: {
        default = import ./shell.nix {
          inherit pkgs;
        };
      });

      # ===Templates===
      templates = import ./templates;
    };
}
