# Ghostty Keybindings Reference

Linux shortcuts below are Ghostty's defaults plus the tab bindings set in
`config`. macOS uses the equivalent `Cmd` shortcuts (Ghostty's macOS
defaults). For the authoritative, always-current list run:

```sh
ghostty +list-keybinds
```

## Tabs

| Linux | Action |
|-------|--------|
| `Ctrl+Shift+T` | New tab |
| `Ctrl+Shift+W` | Close tab |
| `Ctrl+Shift+Right` / `Ctrl+Tab` | Next tab |
| `Ctrl+Shift+Left` / `Ctrl+Shift+Tab` | Previous tab |
| `Ctrl+Shift+1..9` | Jump to tab by number (also `Alt+1..9`) |

## Splits

| Linux | Action |
|-------|--------|
| `Ctrl+Shift+O` | Split right |
| `Ctrl+Shift+E` | Split down |
| `Ctrl+Alt+Arrows` | Focus split in direction |
| `Ctrl+Shift+Enter` | Zoom / unzoom split |

## Copy & Paste

| Linux | Action |
|-------|--------|
| `Ctrl+Shift+C` | Copy selection |
| `Ctrl+Shift+V` | Paste from clipboard |
| Select text | Auto-copies to clipboard (`copy-on-select`) |

## Scrollback

| Linux | Action |
|-------|--------|
| `Shift+Page_Up` / `Shift+Page_Down` | Scroll page up / down |
| `Shift+Home` / `Shift+End` | Scroll to top / bottom |
| `Ctrl+Shift+Page_Up` / `Page_Down` | Jump to previous / next shell prompt |

## Font Size

| Linux | Action |
|-------|--------|
| `Ctrl+=` / `Ctrl++` | Increase font size |
| `Ctrl+-` | Decrease font size |
| `Ctrl+0` | Reset font size |

## Misc

| Linux | Action |
|-------|--------|
| `Ctrl+Shift+F` | Search scrollback |
| `Ctrl+Shift+P` | Command palette |
| `Ctrl+Shift+,` | Reload `config` |
| `Ctrl+Shift+I` | Toggle terminal inspector |
| `Ctrl+Enter` | Toggle fullscreen |

## How Copy/Paste Works Over SSH + tmux

The clipboard chain: remote app → tmux → Ghostty → system clipboard.

Three pieces make this work:

1. **tmux** has `set -g set-clipboard on` and `allow-passthrough on`, so it
   forwards OSC 52 clipboard escape sequences to the terminal.
2. **Ghostty** has `clipboard-read = allow` and `clipboard-write = allow`, so
   it accepts those sequences and writes to the system clipboard.
3. **Ghostty** has `copy-on-select = clipboard`, so any text you select is
   immediately copied.

### Selecting text inside tmux or vim (mouse grabbed)

When tmux or vim has grabbed the mouse, normal selection sends events to the
app, not Ghostty. To select text with Ghostty instead:

- Hold **Shift** and drag to select — `mouse-shift-capture = false` makes
  Ghostty handle the selection directly instead of passing it to the app.
- The selected text is auto-copied to the clipboard (`copy-on-select`).
- Paste with `Ctrl+Shift+V` / `Cmd+V`.

### Using tmux's own copy mode

- Scroll up with the mouse wheel inside tmux — this enters tmux copy mode.
- Select text by clicking and dragging (tmux handles it).
- tmux sends the selection to Ghostty via OSC 52 → system clipboard.

### Summary

| Scenario | How to select | How it reaches clipboard |
|----------|--------------|------------------------|
| Local shell (no tmux) | Click and drag | Ghostty `copy-on-select` |
| Inside tmux | Mouse wheel to scroll, then drag | tmux OSC 52 → Ghostty |
| Inside tmux (override) | Shift+drag | Ghostty `copy-on-select` |
| Inside vim/emacs over SSH | Shift+drag | Ghostty `copy-on-select` |
