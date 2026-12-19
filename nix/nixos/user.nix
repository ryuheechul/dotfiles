# accept username
{ username }:
# and return importable nixos module so `../../bootstrap/foundation/nixos/gen-configuration.sh` can stay minimal
{ pkgs, config, ... }:

let
  user =
    # groups might be reflected only after re-login
    let
      # check `./recipes/podman-rootful-docker.nix` for more info
      is-rootful-podman-used-in-place-of-docker =
        config.virtualisation.podman.dockerSocket.enable && !config.virtualisation.docker.enable;
      groups =
        [ ]
        ++ pkgs.lib.optionals config.virtualisation.docker.enable [ "docker" ]
        ++ pkgs.lib.optionals is-rootful-podman-used-in-place-of-docker [ "podman" ]
        ++ pkgs.lib.optionals config.services.syncthing.enable [ "syncthing" ]
        # uncomment below when debugging only since unless user need to run `ydotool` all that much
        # ++ pkgs.lib.optionals config.programs.ydotool.enable [
        #   config.programs.ydotool.group
        # ]
        # ./recipes/mlg.nix is a good example of using ydotool only via a service
        ++ pkgs.lib.optionals config.virtualisation.libvirtd.enable [
          "libvirtd"
          "qemu-libvirtd"
        ]
        # non-root use of hardware acceleration: grants /dev/kvm access so
        # qemu/libvirt guests run with KVM as the user instead of root only;
        # skipped where the kernel has no KVM (/dev/kvm absent)
        ++ pkgs.lib.optionals (builtins.pathExists "/dev/kvm") [ "kvm" ]
        ++ pkgs.lib.optionals config.virtualisation.incus.enable [ "incus-admin" ]
        ++ pkgs.lib.optionals config.services.sunshine.enable [ "input" ]
        ++ pkgs.lib.optionals config.services.davfs2.enable [ "davfs2" ];
    in
    with pkgs.lib;
    {
      # explicitly set to `true` with `mkDefault` in case this becomes a problem
      isNormalUser =
        let
          user = config.users.users.${username};
          # to filter out the case when there is mostly likely `isSystemUser` set but reading it directly here would cause infinite recursion, so check `uid` instead with the value that is mostly goes with `isSystemUser` being true
          shouldBeSystemUser = (user.uid != null) && (user.uid < 1000);
          shouldBeNormalUser = !shouldBeSystemUser;
        in
        mkIf shouldBeNormalUser true;
      uid = mkDefault 1000; # set explicit default value rather than taking it for a chance although most likely it's 1000
      description = mkForce "user is ${username}";
      # NOTE regarding groups:
      # - changes on groups can be seen right away with `cat /etc/group` but not with `groups`
      # - this will take affect at login time which may require rebooting
      # - https://stackoverflow.com/a/7537275/1570165
      extraGroups = mkForce (
        [
          "networkmanager"
          "wheel"
        ]
        ++ groups
      );
      packages = mkMerge [ ]; # since I already manage my packages via ../pkgs
      # if want a package that is NixOS specific look at ./system-pkgs.nix
      shell = mkForce pkgs.zsh;

      # since `~/.ssh/authorized_keys` is being used here, it seems redundant
      # however this is to make ./recipes/pam-sshagent.nix to be a bit more secure
      # by only allowing the built one on `/etc/ssh/authorized_keys.d/$USER`
      openssh.authorizedKeys.keyFiles =
        let
          authorized_keys = builtins.toPath "/home/${username}/.ssh/authorized_keys";
          authorizedKeyFiles =
            [ ] ++ pkgs.lib.optionals (builtins.pathExists authorized_keys) [ authorized_keys ];
        in
        authorizedKeyFiles;
    };
in
{
  # alternative to setting these directly here would be
  # to set this to each module at ./recipes/[module].nix and ./mix-and-match.nix
  # similar to how this file can accept username and return importable module
  users.users."${username}" = user;
  # trusted user so devenv can register per-project cachix caches through
  # the daemon (default pull cache is in ./modules/binary-caches.nix)
  nix.settings.trusted-users = [
    username
  ];
  programs._1password-gui.polkitPolicyOwners =
    pkgs.lib.optionals config.programs._1password-gui.enable
      [ username ];
}
