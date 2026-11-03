{
  config,
  # lib,
  # pkgs,
  ...
}:

{
  config = {
    services.ssh-agent.enable = true;
    sops.secrets."ssh-config.txt" = {
      path = "${config.home.homeDirectory}/.ssh/config";
      format = "binary";
      sopsFile = ../../secrets/ssh-config.txt;
    };

  };
}
