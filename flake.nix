{
  inputs = {
    # Use `nix run .#updater` to update
    # See `packages/updater/default.nix` for release-locked inputs
    # NOTE: adding inputs.nixpkgs.follows will likely make cache miss
    nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixpkgs-multiverse.url = "github:fzakaria/nixpkgs-multiverse";

    # Overlaid onto pkgs in parts/default.nix; modules/xonsh.nix needs it.
    nur = {
      url = "github:nix-community/nur";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    alien.url = "github:thiagokokada/nix-alien";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    import-tree.url = "github:vic/import-tree";
    flake-parts.url = "github:hercules-ci/flake-parts";
    wrapper-modules = {
      url = "github:BirdeeHub/nix-wrapper-modules";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixlib = {
      url = "github:runarsf/nixlib";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    stylix = {
      url = "github:danth/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixvim.url = "github:runarsf/nixvim";

    hyprland.url = "github:hyprwm/Hyprland";
    hyprland-plugins = {
      url = "github:hyprwm/hyprland-plugins";
      inputs.hyprland.follows = "hyprland";
    };
    hypr-dynamic-cursors = {
      url = "github:VirtCode/hypr-dynamic-cursors";
      inputs.hyprland.follows = "hyprland";
    };

    nwg-displays.url = "github:nwg-piotr/nwg-displays/v0.5.0";

    zed.url = "github:zed-industries/zed/v1.29.3";

    vicinae.url = "github:vicinaehq/vicinae/v0.30.1";
    vicinae-extensions = {
      url = "github:vicinaehq/extensions";
      inputs.vicinae.follows = "vicinae";
    };

    zen-browser = {
      url = "github:0xc000022070/zen-browser-flake";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };

    dux-shell = {
      url = "github:duxlabs-dev/dux-shell/stable";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    dux-gop = {
      url = "github:duxlabs-dev/dux-gop";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    dux-plugin-registry = {
      url = "github:duxlabs-dev/dux-plugin-registry";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    noctalia.url = "github:noctalia-dev/noctalia/cachix";

    official-noctalia-plugins = {
      url = "github:noctalia-dev/official-plugins";
      flake = false;
    };
    community-noctalia-plugins = {
      url = "github:noctalia-dev/community-plugins";
      flake = false;
    };

    nix-flatpak.url = "github:gmodena/nix-flatpak";

    nix-update-git = {
      url = "github:yuxqiu/nix-update-git/v0.7.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    stackpkgs = {
      type = "git";
      url = "https://code.thishorsie.rocks/ryze/stackpkgs";
    };

    nixos-hardware.url = "github:nixos/nixos-hardware";

    hytale-launcher.url = "github:JPyke3/hytale-launcher-nix";

    artcraft.url = "github:ipeglin/artcraft-nix";

    helium = {
      url = "github:schembriaiden/helium-browser-nix-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  nixConfig = {
    extra-substituters = [
      "https://noctalia.cachix.org"
    ];
    extra-trusted-public-keys = [
      "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
    ];
  };

  outputs =
    inputs@{
      import-tree,
      flake-parts,
      ...
    }:
    let
      inherit (flake-parts.lib) mkFlake;

      # lib/ is read here instead of by import-tree, so its files are plain
      # functions rather than flake modules.
      myLib = import ./lib { inherit inputs; };

      # Everything but hosts and users. Other flakes import it and set
      # hosts.<name> and users.<name>; they need these inputs too.
      shared = {
        imports = [
          (import-tree [
            ./parts
            ./modules
            ./packages
          ])
        ];

        _module.args.lib' = myLib.lib';
        flake.lib = myLib.own;
      };
    in
    mkFlake { inherit inputs; } {
      imports = [
        shared
        (import-tree [
          ./hosts
          ./users
        ])
      ];

      flake.flakeModules.default = shared;
    };
}
