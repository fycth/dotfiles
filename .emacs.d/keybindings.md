# Emacs Keybindings Reference

## Navigation & Buffers

| Key | Command | Description |
|-----|---------|-------------|
| `C-x b` | consult-buffer | Switch buffer with preview |
| `C-x C-r` | consult-recent-file | Open recent file |
| `M-y` | consult-yank-pop | Browse kill ring |
| `M-i` | imenu | Jump to symbol in buffer |
| `M-o` | other-window | Switch to other window |
| `S-<arrows>` | windmove | Move between windows by direction |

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

## C / C++

Active in `c-ts-mode` and `c++-ts-mode` buffers. Compilation defers to the
project's build system (CMake or Make); only single-file buffers get the
`g++ -std=c++23` fast path.

| Key | Command | Description |
|-----|---------|-------------|
| `C-c C-c` | my/cpp-compile | Build with CMake or Make; single-file buffers compile with `g++ -std=c++23` |
| `C-c C-r` | my/cpp-run | Build and run the current single-file buffer (C++23); refused in CMake/Make projects |
| `C-c C-f` | my/cpp-format | Format on demand with the project's `.clang-format` (LLVM fallback) |

C/C++ buffers also get LSP features from clangd via Eglot (when `clangd` is
installed), using Eglot's standard bindings. The C++ standard itself always
comes from the project's build configuration; these bindings never inject one
except for the explicit single-file commands above.

## Rust

Active in `rust-ts-mode` buffers. Build and test defer to the project's
Cargo setup; only single-file buffers get the `rustc --edition 2024` fast
path.

| Key | Command | Description |
|-----|---------|-------------|
| `C-c C-c` | my/rust-compile | `cargo build` in a Cargo project; single-file buffers compile with `rustc --edition 2024` |
| `C-c C-t` | my/rust-test | Run `cargo test` (refused outside a Cargo project) |
| `C-c C-r` | my/rust-run | Build and run the current single-file buffer (refused in Cargo projects) |
| `C-c C-f` | my/rust-format | Format on demand: rust-analyzer via Eglot, else `rustfmt` with the single-file edition |

Rust buffers also get LSP features from rust-analyzer via Eglot (when
`rust-analyzer` is installed), with clippy-on-save checks and inlay hints.
The Rust edition and toolchain always come from the project's
`Cargo.toml` / `rust-toolchain.toml`; these bindings never inject one
except for the explicit single-file commands above.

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

## Markdown Structure Editing

Active in `markdown-mode` (and `gfm-mode`, which inherits its keymap). The
commands are org-mode-like: `M-<up>`/`M-<down>` move the smallest block at
point, `M-S-<up>`/`M-S-<down>` move the whole enclosing section.

| Key | Command | Description |
|-----|---------|-------------|
| `M-<up>` / `M-<down>` | my/markdown-move-block-up/down | Move the block at point up/down one sibling |
| `M-S-<up>` / `M-S-<down>` | my/markdown-move-section-up/down | Move the enclosing heading section (from anywhere inside it) |
| `C-c <up>` / `C-c <down>` | my/markdown-move-block-up/down | Arrow-free alias for block movement |
| `C-c C-x u` / `C-c C-x d` | my/markdown-move-block-up/down | Arrow-free alias for block movement |

Blocks, smallest first: heading subtree; list item with its children (ordered
siblings are renumbered); table row; paragraph; fenced code block; blockquote;
HTML block; horizontal rule. Blocks never cross their parent (a list item stays
in its list, a block stays in its section, a heading stays at its level), and
YAML front matter is immovable. An active region moves as one unit, and
`C-u N` repeats the move.

Platform notes: on macOS `Cmd` is `Meta`, so `M-<up>` is `Cmd+Up`; on Linux
`Alt` is `Meta`. Terminal Emacs may not deliver `M-<arrow>` as a single key
event - use the `C-c <up>`/`C-c <down>` (or `C-c C-x u`/`C-c C-x d`) aliases
there.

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
