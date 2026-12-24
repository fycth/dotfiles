# Dotfiles

Cross-platform dotfiles for macOS and Linux.

## Quick Start

```bash
git clone https://github.com/fycth/dotfiles ~/dotfiles
cd ~/dotfiles
make install
```

## Commands

| Command         | Description                              |
|-----------------|------------------------------------------|
| `make install`  | Full setup (clone deps + create symlinks)|
| `make check`    | Show what's installed vs missing         |
| `make deps`     | Clone git dependencies only              |
| `make symlinks` | Create symlinks only                     |
| `make quicklisp` | Install Quicklisp into `~/.local/opt/quicklisp` if a Lisp + curl are found |
| `make fonts`    | Install the Maple Mono font if missing   |
| `make wscons`   | Install NetBSD console font config (NetBSD + doas) |
| `make test-emacs` | Run the Emacs Lisp test suite (ERT)    |
| `make update`   | Pull latest for git dependencies         |
| `make clean`    | Remove symlinks (keeps cloned repos)     |

## What Gets Installed

### Git Dependencies (cloned automatically)
- oh-my-zsh
- powerlevel10k theme
- zsh-completions
- zsh-syntax-highlighting

### Symlinked Configs
- Shell: `.zshrc`, `.zshenv.sh`, `.zlogin.sh`
- Git: `.gitconfig`, `.gitignore_global`, `.gitmessage`, `.git_template/`
- Editors: `.emacs.d/`, `.config/nvim/`
- Terminal: `.config/ghostty/`, `.Xresources` (xterm)
- Window manager: `.ctwmrc` (Motif/CDE-style 3D chrome; linked only when
  `ctwm` is installed; start it with `ctwm-session` so clipboard sync and
  the status widget run)
- Other: `.mvn/`

### NetBSD console (copied, not symlinked)
- `cfg/wscons.conf` → `/etc/wscons.conf` via `make wscons` (NetBSD + doas only;
  otherwise reported as a recommended manual step). Loads the Spleen 8x16 font
  for a 160x50 console.

### Quicklisp (downloaded automatically)
- [Quicklisp](https://www.quicklisp.org/beta/) - bootstrapped with the first
  available Common Lisp implementation (`sbcl`, `ccl`, `ecl`, `clisp`, `abcl`,
  or `clasp`) into `~/.local/opt/quicklisp`; skipped if already installed, if
  no implementation is found, or if `curl` is missing.

### Fonts (downloaded automatically)
- [Maple Mono](https://github.com/subframe7536/maple-font) - both the plain
  `Maple Mono` (used by Emacs) and `Maple Mono NF` (used by Ghostty) builds.
  Pulled from GitHub releases into `~/.local/share/fonts` (Linux) or
  `~/Library/Fonts` (macOS); skipped if already present.

## Emacs

The Emacs config lives in `.emacs.d/` (symlinked into `~/.emacs.d`) and
targets Emacs 31 on macOS and Linux.

### Markdown editing

Markdown files (`.md`, `.markdown`) open in `markdown-mode`. The structure
editing commands work like org-mode: `M-<up>`/`M-<down>` move the smallest
block at point, while `M-S-<up>`/`M-S-<down>` move the whole enclosing section
from anywhere inside it.

| Key | What it moves |
|-----|---------------|
| `M-<up>` / `M-<down>` | The smallest block at point, one sibling position |
| `M-S-<up>` / `M-S-<down>` | The whole enclosing heading section |
| `C-c <up>` / `C-c <down>` | Arrow-free alias for block movement |
| `C-c C-x u` / `C-c C-x d` | Arrow-free alias for block movement |

What counts as a block, smallest first:

- a heading line moves with its whole subtree
- a list item moves with its children; ordered siblings are renumbered
- a table row moves within its table
- a paragraph, fenced code block, blockquote, HTML block, or horizontal rule
  moves on its own within its section

A block never crosses its parent: a list item stays in its list, a block stays
in its section, and a heading stays at its level. At the first or last position
the command is a no-op with a message. YAML front matter is immovable and
nothing can move above it. With an active region, the whole region moves as one
unit. A numeric prefix repeats the move (`C-u 3 M-<up>`).

Other useful `markdown-mode` bindings:

| Key | Command |
|-----|---------|
| `TAB` / `S-TAB` | Cycle subtree folding / cycle global folding |
| `C-c C-l` | Insert link |
| `C-c C-i` | Insert image |
| `M-RET` | Insert list item |
| `C-c <left>` / `C-c <right>` | Promote / demote heading or list item |
| `C-c S-<up>` / `C-c S-<down>` | Delete / insert table row |
| `C-c S-<left>` / `C-c S-<right>` | Delete / insert table column |

Platform notes: on macOS `Cmd` is `Meta`, so `M-<up>` means `Cmd+Up`; on Linux
`Alt` is `Meta`. Terminal Emacs may not deliver `M-<arrow>` as a single key
event - use `C-c <up>`/`C-c <down>` (or `C-c C-x u`/`C-c C-x d`) there.

## Required Tools

- `git`
- `zsh`

## Recommended Tools

Run `make check` to see what's installed. Optional but recommended:

- `fzf` - fuzzy finder
- `fd` - fast find replacement
- `rg` (ripgrep) - fast grep replacement
- `lsd` - ls replacement
- `nvim` - neovim
- `emacs`
- `diff-so-fancy` - better git diffs
- `ag` - the silver searcher

macOS-specific:
- `gsed` - GNU sed
- `trash` - safe rm replacement

## Re-running

The Makefile is re-entrant. Running `make install` multiple times is safe:
- Existing symlinks are skipped
- Already cloned repos are skipped
- Existing non-symlinked files are reported (won't overwrite)

## Recommended software

- The Universal Document Viewer: [Okuklar](https://okular.kde.org/)
- Music Player: [DeaDBeeF](https://github.com/DeaDBeeF-Player/deadbeef)
- Terminal: [Ghostty](https://ghostty.org/)
- Font: [Maple Mono](https://github.com/subframe7536/maple-font) - installed by `make install` / `make fonts`

