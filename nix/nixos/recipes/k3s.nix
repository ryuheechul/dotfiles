{ config, pkgs, ... }:

# https://wiki.nixos.org/wiki/Kubernetes

# Quick test:
# ```
# # 1.
# k3s-get-kubeconfig
# # 2.
# export KUBECONFIG=~/.k3s/.kube/config
# # 3.
# kubectl run nginx --image=nginx --port=80
# ```
{
  services.k3s.enable = true;

  networking.firewall =
    let
      allowedTCPPorts = [
        6443 # K3s API server (pods reach it via ClusterIP 10.43.0.1:443 -> host:6443)
        10250 # Kubelet API/metrics (used by metrics-server to scrape node/pod CPU & RAM)
      ];
      allowedUDPPorts = [
      ];
      cniInterface = if config.networking.nftables.enable then "cni*" else "cni+";
    in
    {
      # Allow K3s pods (via cni0) to reach the host's K3s API server (6443) and DNS (53)
      # without exposing 6443 externally or trusting all pod-to-host ports.
      interfaces.${cniInterface} = {
        allowedTCPPorts = allowedTCPPorts;
        allowedUDPPorts = allowedUDPPorts;
      };
    };

  environment.systemPackages =
    let
      k3s-get-kubeconfig = pkgs.writeShellApplication {
        name = "k3s-get-kubeconfig";
        runtimeInputs = [ pkgs.coreutils ];
        text = ''
          target="''${KUBECONFIG:-$HOME/.k3s/.kube/config}"
          mkdir -p "$(dirname "$target")"

          if [ -f "$target" ]; then
            backup="''${target}.bak.$(date +%Y%m%d-%H%M%S)"
            cp -p "$target" "$backup"
            echo "Backed up existing kubeconfig to $backup"
          fi

          echo "sudo will be used to read /etc/rancher/k3s/k3s.yaml to install the copy for you"

          # basically `cp` and `chown` and `chmod` at once
          sudo install --owner "$USER" --group "$(id -gn)" --mode 600 \
            /etc/rancher/k3s/k3s.yaml "$target"
          echo "Installed kubeconfig to $target"
          echo 'Run `export KUBECONFIG="'"''${target}"'"` if needed'
        '';
      };
    in
    [
      pkgs.kubectl
      # By default "KUBECONFIG" is at `/etc/rancher/k3s/k3s.yaml` but owned by root which
      # requires to run `sudo k3s kubectl ...`.
      # And this script below is to assist installing it to the user so regular `kubectl ...`
      # would just work as well.
      k3s-get-kubeconfig
    ];
}
