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

# Make xterm use CLIPBOARD and provide the usual Ctrl+Shift+C/V bindings.
if command -v xrdb >/dev/null 2>&1; then
    xrdb -merge <<'EOF'
XTerm*selectToClipboard: true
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

exec ctwm "$@"
