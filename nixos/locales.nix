{ pkgs, ... }:
{
  config = {
    i18n = {
      inputMethod = {
        enable = true;
        type = "fcitx5";
        fcitx5.addons = [
          pkgs.fcitx5-mozc-ut
          pkgs.fcitx5-gtk
        ];
      };

      defaultLocale = "en_US.UTF-8";
      extraLocaleSettings = {
        LC_ADDRESS = "en_US.UTF-8";
        LC_IDENTIFICATION = "en_US.UTF-8";
        LC_MEASUREMENT = "en_US.UTF-8";
        LC_MONETARY = "en_US.UTF-8";
        LC_NAME = "en_US.UTF-8";
        LC_NUMERIC = "en_US.UTF-8";
        LC_PAPER = "en_US.UTF-8";
        LC_TELEPHONE = "en_US.UTF-8";
        LC_TIME = "en_US.UTF-8";
      };
    };
  };
}
