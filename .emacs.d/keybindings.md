# Emacs Keybindings Reference

## Navigation & Buffers

| Key | Command | Description |
|-----|---------|-------------|
| `C-x b` | consult-buffer | Switch buffer with preview |
| `C-x C-r` | consult-recent-file | Open recent file |
| `M-y` | consult-yank-pop | Browse kill ring |
| `M-i` | imenu | Jump to symbol in buffer |
| `M-o` | other-window | Switch to other window |
| `M-<arrows>` | windmove | Move between windows by direction |

## Search

| Key | Command | Description |
|-----|---------|-------------|
| `M-s l` | consult-line | Search lines in buffer |
| `M-s g` | consult-grep | Grep across files |

## Projects

| Key | Command | Description |
|-----|---------|-------------|
| `C-x p p` | project-switch-project | Switch project (reopens its saved files) |
| `C-x p f` | project-find-file | Find file in current project |
| `C-x p b` | project-switch-to-buffer | Switch to a project buffer |
| `C-x p g` | project-find-regexp | Search across the project |

## Git

| Key | Command | Description |
|-----|---------|-------------|
| `C-x g` | magit-status | Open Magit status |

## Editing

Worth reading — these differ from most editors.

| Key | Command | Description |
|-----|---------|-------------|
| `C-SPC` | set-mark | Start selection |
| `C-w` | kill-region | Cut selection |
| `M-w` | kill-ring-save | Copy selection |
| `C-y` | yank | Paste |
| `C-k` | kill-line | Cut to end of line |
| `M-backspace` | backward-kill-word | Delete word left |
| `M-d` | kill-word | Delete word right |
| `C-/` | undo | Undo |
| `C-g` | keyboard-quit | Cancel / escape out of anything |

## File Tree

| Key | Command | Description |
|-----|---------|-------------|
| `C-c t` | treemacs | Toggle file tree sidebar |

## Buffer Management

| Key | Command | Description |
|-----|---------|-------------|
| `C-x C-b` | ibuffer | List buffers (remapped from list-buffers) |

## macOS

| Modifier | Mapping |
|----------|---------|
| Command | Meta (`M-`) |
| Option | Disabled as modifier |
