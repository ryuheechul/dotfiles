{ ... }:

# Wrap the physical `eth0` uplink in a Layer-2 bridge (`br0`).
# An example usage:
# - Incus VMs/containers receive LAN IPs directly from the main router on the same
#   subnet as the host.
#
# Prerequisites & Caveats:
# - Ensure `eth0` has no active NetworkManager profile (e.g., created via GNOME Settings)
#   claiming DHCP on it; otherwise, delete that profile first so `br0` can own the port:
#     `nmcli connection delete "<profile-name>"`
#   (And tell NetworkManager to ignore these interfaces via `networking.networkmanager.unmanaged`).
# - Layer-2 bridging switches frames directly without routing, so IP forwarding is not
#   required for `br0` itself (though Incus's own `incusbr0` NAT bridge still enables it).

let
  uplink = "eth0";
  bridge = "br0";
  useDHCP = "yes";
in
{
  systemd.network = {
    enable = true;

    netdevs."10-${bridge}" = {
      netdevConfig = {
        Kind = "bridge";
        Name = bridge;
      };
    };

    networks."10-${bridge}-uplink" = {
      matchConfig.Name = uplink;
      networkConfig.Bridge = bridge;
      linkConfig.RequiredForOnline = "no";
    };

    networks."10-${bridge}" = {
      matchConfig.Name = bridge;
      # Set to "yes" so the host also gets a wired LAN IP on `br0`.
      # Set to "no" if the host should rely strictly on another interface (e.g., Wi-Fi).
      networkConfig.DHCP = useDHCP;
      linkConfig.RequiredForOnline = "no";
    };
  };
}
