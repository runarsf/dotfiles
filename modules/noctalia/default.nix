{ inputs, ... }: {
  flake.nixosModules.noctalia = { ... }: {
    nix.settings = {
      extra-substituters = [ "https://noctalia.cachix.org" ];
      extra-trusted-public-keys = [
        "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
      ];
    };
  };

  flake.homeModules.noctalia =
    { config, lib, ... }:
    let
      inherit (lib) mkOption mkIf;
      inherit (lib.types) nullOr pathWith;

      cfg = config.modules.vicinae;
    in
    {
      imports = [
        inputs.noctalia.homeModules.default
      ];

      options.modules.vicinae = {
        avatar = mkOption {
          type = nullOr (pathWith { });
        };
      };

      config = {
        programs.noctalia = {
          enable = true;
          systemd.enable = true;

          customPalettes.nomai-chart-sft = ./palettes/nomai-chart-sft.json;

          settings = {
            bar.default = {
              start = [
                "workspaces"
                "clipboard"
              ];
              center = [
                "clock"
                "media"
              ];
              end = [
                "tray"
                "spacer_3"
                "network"
                "bluetooth"
                "volume"
                "battery"
                "brightness"
                "spacer_2"
                "notifications"
                "control-center"
              ];
              capsule = true;
              capsule_border = "outline_variant";
              capsule_radius = 0;
              concave_edge_corners = false;
              font_family = "ScientificaVector";
              margin_ends = 0;
              radius = 0;
              scale = 1.350000012665987;
              shadow = false;
            };

            control_center.calendar.show_events_card = false;

            lockscreen.enabled = false;
            lockscreen_widgets.enabled = false;

            shell = {
              avatar_path = mkIf (cfg.avatar != null) cfg.avatar;
              corner_radius_scale = 0.0;
              font_family = "ScientificaVector";
              lang = "en-GB";

              panel = {
                control_center_placement = "floating";
                open_near_click_control_center = true;
              };
            };

            theme = {
              builtin = "Ayu";
              custom_palette = "nomai-chart-sft";
              mode = "dark";
              source = "custom";
              sync_color_scheme = false;
              wallpaper_scheme = "soft";

              templates.enable_builtin_templates = false;
            };

            wallpaper.enabled = false;

            widget = {
              control-center.glyph = "snowflake";

              media = {
                hide_when_no_media = true;
                title_scroll = "on_hover";
              };

              spacer_2.type = "spacer";
              spacer_3.type = "spacer";

              tray.hidden = [ "Vicinae" ];
            };
          };
        };
      };
    };
}
