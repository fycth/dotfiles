#!/bin/sh
# Start a ctwm session with the X clipboard daemons running.
#
# ctwm has no autostart hook, so PRIMARY and CLIPBOARD synchronization has to
# be started before ctwm itself.  Use this instead of calling ctwm directly
# from .xinitrc or .xsession.

if ! command -v ctwm >/dev/null 2>&1; then
    echo "ctwm-session: ctwm is not installed" >&2
    exit 1
fi

# Make xterm use CLIPBOARD, provide the usual Ctrl+Shift+C/V bindings, and
# render with Maple Mono NF (a Nerd Font) so Powerlevel10k's prompt glyphs
# display instead of empty boxes.  The default bitmap "fixed" font has no
# glyphs for them, and the .zshrc ascii fallback only covers the wscons text
# console (TERM=wsvt*), not xterm.
if command -v xrdb >/dev/null 2>&1; then
    xrdb -merge <<'EOF'
XTerm*selectToClipboard: true
XTerm*faceName: Maple Mono NF
XTerm*faceSize: 8
XTerm*VT100*translations: #override \n\
    Ctrl Shift <Key>C: copy-selection(SELECT) \n\
    Ctrl Shift <Key>V: insert-selection(SELECT)
EOF
fi

# Keep PRIMARY and CLIPBOARD in sync through the X cutbuffer.  autocutsel is
# optional: plain ctwm still works without it, just without the sync.
if command -v autocutsel >/dev/null 2>&1; then
    autocutsel -fork
    autocutsel -selection PRIMARY -fork
fi

# Start the status widget (network, wifi, battery) in a borderless xterm.
# ctwm has no autostart hook, so this happens before exec ctwm.  The .ctwmrc
# keeps systemmon out of the titlebars, icon manager, window ring and menus.
script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
status_script=""
for candidate in "$script_dir/ctwm-status" "$script_dir/ctwm-status.sh"; do
    if [ -x "$candidate" ]; then
        status_script="$candidate"
        break
    fi
done
if command -v xterm >/dev/null 2>&1 && [ -n "$status_script" ]; then
    # Detach with a double fork so the status xterm is reparented to init
    # instead of remaining a child of ctwm after the exec below.  ctwm sets
    # SIGCHLD to SIG_IGN, and on NetBSD a long-lived child makes ctwm's
    # system() call in f.exec hang in wait4(), freezing the window manager.
    ( xterm -name systemmon -T systemmon -geometry 32x4-0+26 \
            -fn fixed -bg grey70 -fg black -bw 0 -e "$status_script" & )
fi

exec ctwm "$@"
