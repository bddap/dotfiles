# Every suspend (lid, power key, GNOME menu and idle) hibernates to the swap partition after a delay.
# Import from nix/nixos/local/default.nix. A LUKS swap must be in boot.initrd.luks.devices, or boot waits for it forever.
{ config, lib, ... }:
let
  # A swap file needs a resume offset, and a randomly keyed partition loses its image at power-off.
  usable = lib.filter
    (s: lib.hasPrefix "/dev/" s.device && !s.randomEncryption.enable)
    config.swapDevices;
in {
  assertions = [{
    assertion = usable != [ ];
    message = "suspend-then-hibernate.nix needs a swap partition without randomEncryption in swapDevices.";
  }];

  boot.resumeDevice = lib.mkIf (usable != [ ]) (lib.mkDefault (lib.head usable).device);

  # GNOME asks logind for a plain Suspend, which logind's Handle* settings do not cover; every path ends in this unit.
  systemd.services.systemd-suspend.serviceConfig.ExecStart = [
    ""
    "${config.systemd.package}/lib/systemd/systemd-sleep suspend-then-hibernate"
  ];

  # Without a delay systemd stays suspended until the battery is nearly empty.
  systemd.sleep.settings.Sleep.HibernateDelaySec = lib.mkDefault "1h";

  # The driver otherwise drops most video memory across a sleep.
  hardware.nvidia.powerManagement.enable = true;
}
