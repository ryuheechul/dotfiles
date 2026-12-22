{ ... }:

{
  services.openssh.enable = true;
  services.openssh.settings.X11Forwarding = true;
  services.openssh.extraConfig = ''
    # for https://github.com/superbrothers/opener#remote-environment
    # to clean the disconnect socket and prevent connection errors
    StreamLocalBindUnlink yes
  '';

  # better security with disabling password auth on login
  # comment out in case temporarily allowing password auth
  services.openssh.settings.PasswordAuthentication = false;

  # let clients pass their terminal identity through to the login shell
  services.openssh.settings.AcceptEnv = [
    "LC_TERMINAL"
    "LC_TERMINAL_VERSION"
  ];
}
