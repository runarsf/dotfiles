_: {
  flake.nixosModules.keyring =
    { lib, ... }:
    {
      services.oo7.enable = true;
      services.gnome.gnome-keyring.enable = false;
      # Populates SSH_AUTH_SOCK; see modules/ssh.nix.
      services.gnome.gcr-ssh-agent.enable = true;

      # niri.nix pins this to gnome-keyring
      xdg.portal.config.niri."org.freedesktop.impl.portal.Secret" = lib.mkForce "oo7-portal";

      programs.seahorse.enable = true;
    };
}
