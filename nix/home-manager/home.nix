let
  pkgs = import ../nix { };
  nixpkgs-unstable = pkgs.bddap.nixpkgs-unstable;
in { lib, ... }: {
  # Machine-local home-manager config lives in nix/home-manager/local/
  # (gitignored) — same mechanism as nix/nixos/local/ in
  # nix/nixos/default.nix: imported iff present, so a machine without one
  # builds unchanged.
  imports = [ ./headless.nix ./dictate.nix ]
    ++ pkgs.lib.optional (builtins.pathExists ./local/default.nix)
    ./local/default.nix;

  home.username = "a";
  home.homeDirectory = "/home/a";

  # Pins compatibility defaults from the first install — don't bump.
  home.stateVersion = "23.11";

  home.packages = with pkgs; [
    alacritty
    bddap.glacritty
    authenticator
    openscad
    discord
    firefox
    gnome-tweaks
    google-chrome
    gg-jj
    nixpkgs-unstable.deja-dup
    nvtopPackages.full
    slack
    spotify
    telegram-desktop
    bddap.tts-read
    bddap.ledmatrix
    vlc
    xclip
    zoom-us
    open-webui
    code-cursor
    zed-editor
    kdePackages.kolourpaint
    lazydocker
    wl-clipboard
    fswebcam
  ];

  systemd.user.services.tts-read = {
    Unit = {
      Description = "Read selection aloud";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
    };
    Service = {
      ExecStart = "${pkgs.bddap.tts-read}/bin/tts-read --gapplication-service";
      Restart = "on-failure";
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };

  systemd.user.services.ledmatrixd = {
    Unit = {
      Description = "Draw ledmatrix/frame.py from the XDG config dir on the LED Matrix";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
    };
    Service = {
      ExecStart = "${pkgs.bddap.ledmatrix}/bin/ledmatrixd";
      Restart = "on-failure";
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };

  # dconf replaces this list wholesale: shortcuts added in GNOME Settings are
  # dropped on switch, so every custom keybinding has to be declared here.
  # Keep paths named customN: Zoom 6.x stoi-parses the suffix while enumerating
  # these bindings and aborts screen sharing on non-numeric names. See
  # https://github.com/bddap/dotfiles/issues/38.
  dconf.settings = {
    "org/gnome/settings-daemon/plugins/media-keys".custom-keybindings =
      [
        "/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0/"
        "/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom1/"
      ];
    "org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom0" = {
      name = "Read selection aloud";
      command = "${pkgs.bddap.tts-read}/bin/tts-read";
      binding = "<Super>r";
    };
    "org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom1" = {
      name = "New terminal window";
      command = "${pkgs.bddap.glacritty}/bin/glacritty";
      binding = "<Super><Shift>n";
    };
    # Alt+Space belongs to the focused app (Emacs), not the window menu.
    "org/gnome/desktop/wm/keybindings".activate-window-menu =
      lib.hm.gvariant.mkEmptyArray lib.hm.gvariant.type.string;
  };

  # GLib launches Terminal=true desktop entries through xdg-terminal-exec.
  xdg.terminal-exec = {
    enable = true;
    settings.default = [ "glacritty.desktop" ];
  };

  programs.home-manager.enable = true;
}
