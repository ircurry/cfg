{ pkgs, inputs, ... }:
{
  config = {
    i18n = {
      enabled = "fcitx5";
      fticx5.addons = [ pkgs.fcit5-mozc ];
    };
  };
}
