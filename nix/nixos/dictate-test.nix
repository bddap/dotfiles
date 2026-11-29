let
  pkgs = import ../nix { };
  sample = "${pkgs.bddap.dictate.model}/test_wavs/0.wav";
  asUser = "systemd-run --user -M a@ --collect --quiet";
  focusedContext = pkgs.writeShellScript "focused-context" ''
    address=$(sed -n 's/^IBUS_ADDRESS=//p' /home/a/.config/ibus/bus/*)
    su a -c "${pkgs.glib.bin}/bin/gdbus call --address $address --dest org.freedesktop.IBus --object-path /org/freedesktop/IBus --method org.freedesktop.DBus.Properties.Get org.freedesktop.IBus CurrentInputContext" | grep -o "/org/freedesktop/IBus/InputContext_[0-9]*" || true
  '';
  windows = {
    wayland = "${pkgs.gnome-console}/bin/kgx -e";
    x11 = "${pkgs.xterm}/bin/xterm -e";
  };
in (import "${pkgs.path}/nixos/lib" { }).runTest {
  name = "dictate";
  hostPkgs = pkgs;

  nodes.machine = {
    imports = [ ./default.nix "${pkgs.home-manager.src}/nixos" ];
    virtualisation.memorySize = 6144;
    virtualisation.cores = 8;
    home-manager.users.a = {
      imports = [ ../home-manager/dictate.nix ];
      home.stateVersion = "23.11";
    };
  };

  testScript = ''
    import re
    import time

    # keyd makes the physical left Ctrl key Alt.
    SUPER, OTHER_SUPER, W, TAB, SHIFT, ALT = 125, 126, 17, 15, 42, 29
    windows = ${builtins.toJSON windows}

    def keys(*events):
        machine.succeed("${pkgs.ydotool}/bin/ydotool key " + " ".join(f"{code}:{down}" for code, down in events))

    def press():
        keys((SUPER, 1), (W, 1))

    def release():
        keys((W, 0), (SUPER, 0))

    def speak():
        machine.succeed("${asUser} --wait ${pkgs.pipewire}/bin/pw-play --target mouth ${sample}")

    def open_window(name, kind):
        before = machine.succeed("${focusedContext}")
        machine.succeed(f"${asUser} --unit=window-{name} {windows[kind]} sh -c 'stty -icanon; cat > /tmp/{name}'")
        # A press before the window's input context takes focus would have its transcript dropped.
        deadline = time.monotonic() + 60
        # IBus focuses its fake context, InputContext_1, while no window's is.
        while machine.succeed("${focusedContext}") in (before, "/org/freedesktop/IBus/InputContext_1"):
            assert time.monotonic() < deadline, f"{name} never took input focus"
            time.sleep(0.5)
        machine.sleep(3)

    def close_window(name):
        machine.succeed(f"systemctl --user -M a@ stop window-{name}")

    def typed(name):
        return machine.succeed(f"cat /tmp/{name}")

    def assert_one_sentence(name):
        text = typed(name)
        # Through the virtual microphone the name comes out as Phoebe, Phebe or Pebe, and the last full stop comes and goes, from one run to the next.
        assert re.fullmatch(r"Well, I don't wish to see it any more, observed \S+, turning away her eyes\. It is certainly very like the old portrait\.? ", text), text

    machine.wait_for_unit("home-manager-a.service")
    machine.wait_for_file("/run/user/1000/wayland-0")
    # The daemon reads key events from its stdin once the model is loaded.
    machine.wait_until_succeeds("grep -q '^0 0x0 ' /proc/$(pgrep -u a -f bin/.dictate-wrapped)/syscall", timeout=300)
    machine.succeed("systemd-run --collect --quiet ${pkgs.ydotool}/bin/ydotoold")
    machine.succeed("${asUser} ${pkgs.pipewire}/bin/pw-loopback --capture-props='media.class=Audio/Sink node.name=mouth' --playback-props='media.class=Audio/Source node.name=mic'")
    machine.sleep(10)
    machine.send_key("esc")
    machine.sleep(1)
    machine.send_key("esc")

    for kind in windows:
        with subtest(f"speech typed into a {kind} window"):
            open_window(kind, kind)
            press()
            machine.sleep(1)
            speak()
            release()
            machine.wait_until_succeeds(f"test -s /tmp/{kind}", timeout=60)
            machine.sleep(2)
            machine.screenshot(f"{kind}-typed")
            assert_one_sentence(kind)
            machine.copy_from_machine(f"/tmp/{kind}")
            sentence = typed(kind)

        with subtest(f"a tap types nothing into a {kind} window"):
            press()
            release()
            machine.sleep(10)
            assert typed(kind) == sentence

        with subtest(f"neither a session-bus caller nor a write to the daemon's end of its pipes makes it type into a {kind} window"):
            machine.fail("${asUser} --wait --pipe ${pkgs.glib.bin}/bin/gdbus call --session --dest org.gnome.Shell --object-path /org/gnome/Shell/Extensions/Dictate --method org.gnome.Shell.Extensions.Dictate.Type injected")
            daemon = machine.succeed("pgrep -u a -f bin/.dictate-wrapped").strip()
            for fd in machine.succeed(f"ls /proc/{daemon}/fd").split():
                machine.fail(f"su a -c 'echo injected > /proc/{daemon}/fd/{fd}'")
            machine.sleep(5)
            assert typed(kind) == sentence

        close_window(kind)

    with subtest("a transcript is dropped when focus moves before it arrives"):
        open_window("elsewhere", "x11")
        open_window("dictated", "wayland")
        dictated = machine.succeed("${focusedContext}")
        press()
        machine.sleep(1)
        speak()
        release()
        keys((ALT, 1), (TAB, 1), (TAB, 0), (ALT, 0))
        machine.sleep(20)
        assert machine.succeed("${focusedContext}") not in (dictated, "")
        assert typed("dictated") == "", typed("dictated")
        assert typed("elsewhere") == "", typed("elsewhere")
        close_window("dictated")
        close_window("elsewhere")

    for other, name in [(OTHER_SUPER, "the other Super key"), (SHIFT, "Shift")]:
        with subtest(f"speech after W is released while {name} is held is not transcribed"):
            open_window("held-key", "wayland")
            press()
            machine.sleep(1)
            speak()
            keys((other, 1))
            keys((W, 0))
            speak()
            keys((other, 0), (SUPER, 0))
            machine.wait_until_succeeds("test -s /tmp/held-key", timeout=60)
            machine.sleep(10)
            text = typed("held-key")
            assert text.count("turning away her eyes") == 1 and text.count("portrait") == 1, text
            close_window("held-key")
            machine.succeed("rm /tmp/held-key")

    with subtest("a recording whose release never arrives stops at the limit and types nothing"):
        open_window("held", "wayland")
        press()
        start = time.monotonic()
        machine.sleep(1)
        speak()
        machine.wait_until_fails("pgrep -u a -x pw-record", timeout=150)
        stopped = time.monotonic() - start
        assert 115 < stopped < 135, stopped
        release()
        machine.sleep(20)
        assert typed("held") == "", typed("held")

    with subtest("the next press after the limit is transcribed"):
        press()
        machine.sleep(1)
        speak()
        release()
        machine.wait_until_succeeds("test -s /tmp/held", timeout=60)
        machine.sleep(2)
        assert_one_sentence("held")
        close_window("held")
  '';
}
