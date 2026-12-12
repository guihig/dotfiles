{
  flake.modules.nixos.networking = {pkgs, ...}: {
    networking = {
      # Cloudflare DNS
      nameservers = [
        "1.1.1.1"
        "1.0.0.1"
        "2606:4700:4700::1111"
        "2606:4700:4700::1001"
      ];
      networkmanager = {
        enable = true;
        plugins = [pkgs.networkmanager-openvpn];
        # Don't let DHCP-provided DNS (router / Google) override the nameservers above
        dns = "none";
      };
      firewall = {
        enable = false;
        allowedTCPPorts = [3000];
      };
    };
  };
}
