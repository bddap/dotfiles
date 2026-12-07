# The system configuration (built by ./nixos-build).
{ lib, ... }:
let pkgs = import ../nix { };
in {
  # Host-specific SYSTEM config lives in nix/nixos/local/ (gitignored):
  # networking.hostName, the nixos-generate-config hardware-configuration.nix,
  # any per-machine tuning. (Machine-local home-manager config has the same
  # mechanism in nix/home-manager/local/.) Imported iff present.
  # ./install-to-disk populates it on new machines; it is never carried from
  # one machine to another.
  imports = [ ./sandboxes ] ++ (
    if builtins.pathExists ./local/default.nix
    then [ ./local/default.nix ]
    else [ ]);

  # Placeholders so the tree evaluates on a fresh clone (no
  # nix/nixos/local/ yet). A real machine's local/ overrides these via
  # normal priority (mkDefault loses to any plain definition).
  fileSystems."/" = lib.mkDefault { device = "none"; fsType = "tmpfs"; };
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";

  virtualisation.libvirtd.enable = true;

  boot = {
    loader.systemd-boot.enable = true;

    # CVE-2026-31431 (algif_aead): default linux_6_12 has no backport yet.
    # Pin to 6.18 LTS, which carries the fix from 6.18.22 onward.
    kernelPackages = pkgs.linuxPackages_6_18;
  };

  # Delete once the nixpkgs pin carries cacert >= 3.131.1, which drops this root.
  security.pki.caCertificateBlacklist = [ "emSign ECC Root CA - G3" ];
  # uv otherwise trusts its bundled roots, which the line above does not reach.
  environment.etc."xdg/uv/uv.toml".text = "system-certs = true\n";

  hardware.bluetooth.enable = true;

  # steam wants this
  hardware.graphics.enable32Bit = true;

  hardware.keyboard.zsa.enable = true;

  networking.networkmanager.enable = true;

  time.timeZone = "America/Los_Angeles";
  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    LC_ADDRESS = "en_US.UTF-8";
    LC_IDENTIFICATION = "en_US.UTF-8";
    LC_MEASUREMENT = "en_US.UTF-8";
    LC_MONETARY = "en_US.UTF-8";
    LC_NAME = "en_US.UTF-8";
    LC_NUMERIC = "en_US.UTF-8";
    LC_PAPER = "en_US.UTF-8";
    LC_TELEPHONE = "en_US.UTF-8";
    LC_TIME = "en_US.UTF-8";
  };

  services.avahi = {
    enable = true;
    nssmdns4 = true;
    publish = {
      enable = true;
      userServices = true;
    };
  };

  services.xserver = {
    enable = true;

    videoDrivers = [ "amdgpu" "intel" ];

    xkb.layout = "us";
    xkb.variant = "";
  };

  services.displayManager.gdm.enable = true;
  services.desktopManager.gnome.enable = true;
  # GNOME suspends on a power-key tap only while its session handles the key; logind's default, poweroff, applies otherwise.
  services.logind.settings.Login.HandlePowerKey = "suspend";

  # Swap left alt and left ctrl everywhere (console, X, GNOME Wayland) at the
  # evdev level, so no per-desktop or per-user setup is needed.
  services.keyd = {
    enable = true;
    keyboards.default = {
      ids = [ "*" ];
      settings.main = {
        leftalt = "layer(control)";
        leftcontrol = "layer(alt)";
      };
    };
  };

  services.displayManager.autoLogin.enable = true;
  services.displayManager.autoLogin.user = "a";

  services.gnome.localsearch.enable = false;

  services.printing.enable = true;

  services.pulseaudio.enable = false;
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };

  programs.fish.enable = true;
  programs.nix-ld.enable = true;
  programs.virt-manager.enable = true;

  users.users.a = {
    isNormalUser = true;
    description = "a";
    extraGroups = [ "networkmanager" "wheel" "libvirtd" "kvm" ];
    packages = [ pkgs.home-manager ];
    shell = pkgs.fish;
  };

  fonts.packages = [ pkgs.comic-mono ];

  # Workaround for GNOME autologin: https://github.com/NixOS/nixpkgs/issues/103746#issuecomment-945091229
  systemd.services."getty@tty1".enable = false;
  systemd.services."autovt@tty1".enable = false;

  nixpkgs.config.allowUnfree = true;

  environment.systemPackages = [ ]; # use home-manager instead

  # Tried this, too much effort so gnome is manually configured for now
  # [org/gnome/desktop/input-sources]
  # xkb-options=['terminate:ctrl_alt_bksp']
  # [org/gnome/desktop/wm/keybindings]
  # toggle-fullscreen=['<Control><Super>f']
  # [org/gnome/nautilus/preferences]
  # migrated-gtk-settings=true
  # [org/gtk/gtk4/settings/file-chooser]
  # show-hidden=true

  services.openssh = {
    enable = true;
    settings.PasswordAuthentication = false;
    settings.KbdInteractiveAuthentication = false;
  };

  # Pins stateful-data defaults from the first install — don't bump.
  system.stateVersion = "23.11";

  # Framework Laptop 16 LED Matrix, its serial port included. uaccess only takes effect
  # in a rules file ordered before systemd's 73-seat-late.rules; extraRules land in 99.
  services.udev.packages = [
    (pkgs.writeTextDir "lib/udev/rules.d/70-ledmatrix.rules" ''
      SUBSYSTEMS=="usb", ATTRS{idVendor}=="32ac", ATTRS{idProduct}=="0020", MODE="0660", TAG+="uaccess"
    '')
  ];

}
