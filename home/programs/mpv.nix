{ ... }:
{
  config = {
    programs.mpv.enable = true;
    xdg.mimeApps.defaultApplications = {
      "video/matroska" = "mpv.desktop";
      "video/matroska-3d" = "mpv.desktop";
      "audio/matroska" = "mpv.desktop";
      "application/octet-stream" = "mpv.desktop";
      "video/avi" = "mpv.desktop";
      "video/msvideo" = "mpv.desktop";
      "video/x-msvideo" = "mpv.desktop";
      "video/mp4" = "mpv.desktop";
      "audio/mp4" = "mpv.desktop";
    };
  };
}
