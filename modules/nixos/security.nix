{
  lib,
  ...
}:
{
  # security.pam.services.hyprlock = { };
  # security.pam = { enable = true; };
  security.polkit = {
    enable = true;
  };
}
