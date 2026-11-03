{ config, lib, ... }:
let
  cfg = config.hm.nocturne.wayland.compositor;
in
{
  config = lib.mkIf (cfg.name == null) {
    services = {
      # Enable the KDE Plasma Desktop Environment.
      # displayManager.plasma-login-manager.enable = true;
      desktopManager.plasma6.enable = true;
    };
  };
}
