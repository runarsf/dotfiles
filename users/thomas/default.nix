_: {
  # UPDATE: Needed for solidtime-desktop. Drop once it moves to a supported electron.
  nixpkgsConfig.permittedInsecurePackages = [ "electron-41.10.7" ];

  users.thomas = {
    root = ./.;

    stateVersion = "24.11";

    modules = [
      {
        sops = {
          privateKeys = [
            "id_priv"
            "id_ntnu"
          ];
        };
        ssh = {
          keys = [
            {
              name = "id_priv";
              key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIL8glmBsdfxRsQxzZrljQynBF09jljQD4KIH33Kcx9Hw";
            }
            {
              name = "id_nix";
              key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFw8lBpuv2bWKYxxXeeG6pZ7Ut2GCtjuEbuvVEp9DmeY";
            }
            {
              name = "id_ntnu";
              key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBYghkkwi+HG+q91Xhcdc+Ac8wYdIo8BzUZKUPa2/00f";
            }
          ];
          hostKeys = {
            "git.ntnu.no" = "id_ntnu";
            "git.gvk.idi.ntnu.no" = "id_ntnu";
          };
        };
        stylix = {
          wallpaper = ./_config/wallpapers/nomai_chart.png;
          cursor = "wii";
        };
        git = {
          name = "Thomas Espervik";
          email = "thoesp@protonmail.com";
          emailSelector.extraEmails = [ "thomes@stud.ntnu.no" ];
        };
        zen = {
          customPrefs = {
            "zen.urlbar.replace-newtab" = true;
          };
        };
        matrix = {
          clients = [
            "element"
            "sable"
          ];
        };
        wezterm = {
          bitmapFont = true;
        };
        noctalia = {
          bongocat = {
            enable = true;
            devices = [ "/dev/input/event6" ];
            tappy_mode = true;
          };
        };
      }
      "quantum-moon"
      "hyprland"
      # "dux"
      "yazi"
      "nushell"
      "fastfetch"
      "docker"
      "japanese"
    ];

    home = { pkgs, ... }: {
      home.packages = with pkgs; [
        solidtime-desktop
        spotify
      ];
    };
  };
}
