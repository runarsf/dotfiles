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
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      inherit (lib)
        mkOption
        mkEnableOption
        mkIf
        optionals
        throwIf
        ;
      inherit (lib.types)
        listOf
        nullOr
        pathWith
        str
        ;

      cfg = config.modules.noctalia;
    in
    {
      imports = [
        inputs.noctalia.homeModules.default
      ];

      options.modules.noctalia = {
        avatar = mkOption {
          type = nullOr (pathWith { });
        };
        bongocat = {
          enable = mkEnableOption "Whether to enable bongocat in Noctalia";
          devices = mkOption {
            type = listOf str;
            default = [ ];
          };
          tappy_mode = mkEnableOption "Whether to enable bongocat tappy mode";
        };
      };

      config = {
        programs.noctalia = {
          enable = true;
          systemd.enable = true;

          customPalettes.nomai-chart-sft = ./palettes/nomai-chart-sft.json;

          # xdg-open for sticky-notes and rss-notifier; hyprctl comes from the system
          extraPackages = [ pkgs.xdg-utils ];

          settings = {
            bar.default = {
              start = [
                "workspaces"
                "spacer_4"
                "toggle"
                "spacer_5"
                "clipboard"
                "bar"
                "badge"
              ]
              ++ optionals cfg.bongocat.enable [
                "spacer_6"
                "cat"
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

            plugins = {
              enabled = [
                "maddingo/hypr-layout-switcher"
                "ahmedhossamdev/sticky-notes"
                "nilsonlinux/rss-notifier"
              ]
              ++ optionals cfg.bongocat.enable [
                "noctalia/bongocat"
              ];

              # replaces the built-in git sources; nix pins the revision
              source = [
                {
                  name = "official";
                  kind = "path";
                  location = "${inputs.official-noctalia-plugins}";
                  enabled = true;
                }
                {
                  name = "community";
                  kind = "path";
                  location = "${inputs.community-noctalia-plugins}";
                  enabled = true;
                }
              ];
            };

            plugin_settings = {
              "ahmedhossamdev/sticky-notes" = {
                no_colors = true;
                panel_placement = "floating";
                use_wallpaper_colors = true;
              };

              "nilsonlinux/rss-notifier".Panel_placement = "floating";
            };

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
              badge.type = "nilsonlinux/rss-notifier:badge";
              bar.type = "ahmedhossamdev/sticky-notes:bar";
              toggle.type = "maddingo/hypr-layout-switcher:toggle";

              cat = mkIf cfg.bongocat.enable {
                type = "noctalia/bongocat:cat";
                input_devices =
                  throwIf (cfg.bongocat.devices == [ ])
                    "At least one input device must be set for bongocat to work. You can find these by name in /dev/input/by-id, but (it seems) the plugin cannot follow symlinks, so trace the named entry you want back to the corresponding event in the parent directory."
                    cfg.bongocat.devices;
                audio_spectrum = cfg.bongocat.tappy_mode;
                tappy_mode = cfg.bongocat.tappy_mode;
              };

              control-center.glyph = "snowflake";

              media = {
                hide_when_no_media = true;
                title_scroll = "on_hover";
              };

              spacer_2.type = "spacer";
              spacer_3.type = "spacer";
              spacer_4.type = "spacer";
              spacer_5.type = "spacer";
              spacer_6.type = "spacer";

              tray.hidden = [ "Vicinae" ];
            };
          };
        };
        home.packages = with pkgs; optionals cfg.bongocat.enable [ evtest ];
      };
    };
}
