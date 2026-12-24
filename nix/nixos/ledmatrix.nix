# The Framework Laptop 16 LED Matrix: ledmatrixd, ledmatrix-flash and access to the module.
# Import from nix/nixos/local/default.nix.
let pkgs = import ../nix { };
in {
  environment.systemPackages = [ pkgs.bddap.ledmatrix ];

  systemd.user.services.ledmatrixd = {
    description = "Draw ledmatrix/frame.py from the XDG config dir on the LED Matrix";
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    wantedBy = [ "graphical-session.target" ];
    serviceConfig = {
      ExecStart = "${pkgs.bddap.ledmatrix}/bin/ledmatrixd";
      Restart = "on-failure";
    };
  };

  # uaccess only takes effect in a rules file ordered before systemd's 73-seat-late.rules;
  # extraRules land in 99.
  services.udev.packages = [
    (pkgs.writeTextDir "lib/udev/rules.d/70-ledmatrix.rules" ''
      SUBSYSTEMS=="usb", ATTRS{idVendor}=="32ac", ATTRS{idProduct}=="0020", MODE="0660", TAG+="uaccess"
    '')
  ];
}
