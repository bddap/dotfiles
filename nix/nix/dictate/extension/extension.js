import Clutter from 'gi://Clutter';
import Gio from 'gi://Gio';
import GLib from 'gi://GLib';
import IBus from 'gi://IBus';
import Meta from 'gi://Meta';
import Shell from 'gi://Shell';

import {Extension} from 'resource:///org/gnome/shell/extensions/extension.js';
import {getIBusManager} from 'resource:///org/gnome/shell/misc/ibusManager.js';
import * as Main from 'resource:///org/gnome/shell/ui/main.js';

const KEY = '<Super>w';
const LIMIT_SECONDS = 120;
const MODIFIERS_BUT_LOCKS = Clutter.ModifierType.SHIFT_MASK | Clutter.ModifierType.CONTROL_MASK |
    Clutter.ModifierType.MOD1_MASK | Clutter.ModifierType.MOD3_MASK | Clutter.ModifierType.MOD4_MASK |
    Clutter.ModifierType.MOD5_MASK | Clutter.ModifierType.SUPER_MASK | Clutter.ModifierType.HYPER_MASK |
    Clutter.ModifierType.META_MASK;
const DAEMON = '@dictate@';

export default class Dictate extends Extension {
    enable() {
        this._utterance = 0;
        this._focus = 0;
        this._spawn();
        this._action = global.display.grab_accelerator(KEY,
            Meta.KeyBindingFlags.TRIGGER_RELEASE | Meta.KeyBindingFlags.IGNORE_AUTOREPEAT);
        Main.wm.allowKeybinding(Meta.external_binding_name_for_action(this._action), Shell.ActionMode.NORMAL);
        this._activated = global.display.connect('accelerator-activated', (display, action) => {
            if (action === this._action) {
                this._release();
                this._press();
            }
        });
        this._deactivated = global.display.connect('accelerator-deactivated', (display, action) => {
            if (action === this._action)
                this._release();
        });
        // Mutter matches the key's release only while the modifiers are those it was pressed with.
        this._keymap = Clutter.get_default_backend().get_default_seat().get_keymap();
        this._stateChanged = this._keymap.connect('state-changed', () => {
            if (this._modifiers() !== this._pressedModifiers)
                this._release();
        });
        // IBus commits panel text to whichever input context is focused when the commit arrives; the window focus is seen first, the field focus only through IBus.
        const ibus = getIBusManager();
        this._ibusChanged = ['focus-in', 'focus-out', 'ready'].map(signal => ibus.connect(signal, () => this._focusChanged()));
        this._windowChanged = global.display.connect('notify::focus-window', () => this._focusChanged());
    }

    disable() {
        const ibus = getIBusManager();
        this._ibusChanged.forEach(id => ibus.disconnect(id));
        global.display.disconnect(this._windowChanged);
        this._keymap.disconnect(this._stateChanged);
        global.display.disconnect(this._deactivated);
        global.display.disconnect(this._activated);
        Main.wm.allowKeybinding(Meta.external_binding_name_for_action(this._action), Shell.ActionMode.NONE);
        global.display.ungrab_accelerator(this._action);
        this._release();
        if (this._respawn)
            GLib.source_remove(this._respawn);
        this._respawn = 0;
        const daemon = this._daemon;
        this._daemon = null;
        daemon?.force_exit();
    }

    _modifiers() {
        const [, , mods] = global.get_pointer();
        return mods & MODIFIERS_BUT_LOCKS;
    }

    _focusChanged() {
        this._focus++;
        this._release();
    }

    _press() {
        this._pressedModifiers = this._modifiers();
        const utterance = ++this._utterance;
        this._recording = utterance;
        this._pressed.set(utterance, this._focus);
        this._send(`press ${utterance}`);
        // A hold this long means its release was lost, so its speech was not meant for the window.
        this._limit = GLib.timeout_add_seconds(GLib.PRIORITY_DEFAULT, LIMIT_SECONDS, () => {
            this._limit = 0;
            this._pressed.delete(utterance);
            this._release();
            return GLib.SOURCE_REMOVE;
        });
    }

    _release() {
        if (!this._recording)
            return;
        if (this._limit)
            GLib.source_remove(this._limit);
        this._limit = 0;
        this._send(`release ${this._recording}`);
        this._recording = 0;
    }

    _send(event) {
        try {
            this._daemon.get_stdin_pipe().write_all(new TextEncoder().encode(`${event}\n`), null);
        } catch (e) {
            logError(e, 'Dictate: the daemon is not running');
        }
    }

    _commit(line) {
        const space = line.indexOf(' ');
        const utterance = Number(line.slice(0, space));
        const focus = this._pressed.get(utterance);
        this._pressed.delete(utterance);
        const text = line.slice(space + 1).replace(/\s/gu, ' ').replace(/\p{C}/gu, '');
        if (!text)
            return;
        if (focus !== this._focus) {
            console.warn('Dictate: focus changed or the hold reached its limit, transcript dropped');
            return;
        }
        const panel = getIBusManager()._panelService;
        if (!panel) {
            console.warn('Dictate: IBus is not running, transcript dropped');
            return;
        }
        // The shell is IBus's panel: a panel commit is text, never a key event, and reaches the focused input context however the window talks to IBus.
        panel.commit_text(IBus.Text.new_from_string(`${text} `));
    }

    _spawn() {
        this._respawn = 0;
        if (this._limit)
            GLib.source_remove(this._limit);
        this._limit = 0;
        this._recording = 0;
        this._pressed = new Map();
        let daemon;
        try {
            daemon = Gio.Subprocess.new([DAEMON], Gio.SubprocessFlags.STDIN_PIPE | Gio.SubprocessFlags.STDOUT_PIPE);
        } catch (e) {
            logError(e, 'Dictate: cannot start the daemon');
            this._scheduleRespawn();
            return;
        }
        this._daemon = daemon;
        const transcripts = new Gio.DataInputStream({base_stream: daemon.get_stdout_pipe()});
        const next = () => transcripts.read_line_async(GLib.PRIORITY_DEFAULT, null, (stream, result) => {
            let line;
            try {
                [line] = stream.read_line_finish_utf8(result);
            } catch (e) {
                logError(e, 'Dictate: unreadable transcript');
                if (this._daemon === daemon)
                    next();
                return;
            }
            if (line === null || this._daemon !== daemon)
                return;
            this._commit(line);
            next();
        });
        next();
        daemon.wait_async(null, () => {
            if (this._daemon === daemon)
                this._scheduleRespawn();
        });
    }

    _scheduleRespawn() {
        this._respawn = GLib.timeout_add_seconds(GLib.PRIORITY_DEFAULT, 5, () => {
            this._spawn();
            return GLib.SOURCE_REMOVE;
        });
    }
}
