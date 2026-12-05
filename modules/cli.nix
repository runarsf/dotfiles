{
  self,
  lib',
  inputs,
  ...
}:
{
  flake.homeModules.cli = lib'.mkModule "cli" {
    wants = [ "stylix" ];
    config =
      {
        config,
        lib,
        pkgs,
        ...
      }:
      let
        inherit (pkgs.stdenv.hostPlatform) system;
      in
      {
        programs.fzf = {
          enable = true;
          defaultOptions = [
            "--style=minimal"
            "--info=inline-right"
            "--highlight-line"
            "--color=fg:-1,bg:-1"
          ];
        };
        stylix.targets.fzf.colors.override = {
          bg = "-1";
          fg = "-1";
        };

        # git comes from the git module when it is enabled; its package is wrapped there.
        home.packages =
          lib.optional (!(config.modules.git.enable or false)) pkgs.git
          ++ (with pkgs; [
            vim
            wget
            curl
            zip
            unzip

            bat
            eza
            ripgrep
            fd
            sad

            btop
            ncdu
            dysk
            killall
            moreutils
            watchexec
            expect

            gay
            blahaj
            krabby
            cowsay

            tldr
            dig
            socat
            nmap

            jq
            yq
            fx
            imagemagick
            bc

            yt-dlp
            appimage-run
            inputs.alien.packages.${system}.nix-alien
          ]);

        home.file.".bcrc".text = ''
          define pow(a, b) {
            if (scale(b) == 0) {
              return a ^ b;
            }
            return e(b*l(a));
          }
        '';
      };
  };

  flake.homeModules.stderred =
    { pkgs, ... }:
    let
      inherit (pkgs.stdenv.hostPlatform) system;
    in
    {
      home.sessionVariablesExtra = ''
        # https://unix.stackexchange.com/a/26776
        # https://unix.stackexchange.com/a/53587
        export STDERRED_BLACKLIST="^(niks|nix|nh|ssh|gitui|vim|neovim|just|yazi)$"
        export LD_PRELOAD="${
          self.packages.${system}.stderred
        }/lib/libstderred.so''${LD_PRELOAD:+:$LD_PRELOAD}"
      '';
    };
}
