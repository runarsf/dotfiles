{ lib, ... }:
let
  inherit (builtins) toJSON;
  inherit (lib)
    filter
    splitString
    concatStringsSep
    escapeRegex
    ;

  lua = lib.generators.mkLuaInline;
  mkKeysum =
    mods: key: concatStringsSep " + " (filter (s: s != "") (splitString " " mods) ++ [ key ]);
in
{
  hyprland = {
    inherit lua mkKeysum;

    # [ "zen" "dev.zed.Zed" ] -> "^(zen|dev\\.zed\\.Zed)$"
    fromClassList = classes: "^(${concatStringsSep "|" (map escapeRegex classes)})$";

    # unanchored and unescaped, so entries can be regexes
    fromClassList' = classes: "(${concatStringsSep "|" classes})";

    exec = cmd: "hl.dsp.exec_cmd(${toJSON cmd})";
    onStart = cmd: {
      _args = [
        "hyprland.start"
        (lua "function() hl.exec_cmd(${toJSON cmd}) end")
      ];
    };
    kb = mods: key: dsp: flags: {
      _args = [
        (mkKeysum mods key)
        (lua dsp)
        flags
      ];
    };
  };
}
