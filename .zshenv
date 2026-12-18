# Defines environment variables.
privenv="$HOME/.private-env"
[[ -f "$privenv" ]] && source $privenv

# Browser.
# --------
if [[ "$OSTYPE" == darwin* ]]; then
  export BROWSER='open'
fi

# Editors.
# --------
export PAGER='less'
# EDITOR / VISUAL are resolved after $PATH is assembled - see below.

# Language.
# ---------
# Never `eval "$(locale)"` here: when LANG is unset, locale reports every
# LC_* as POSIX, and those exported values get imported into the systemd
# user manager, where they silently break UTF-8 input for GHC tools
# (hledger: "hGetContents: cannot decode byte sequence starting from 208").
if [[ -z "$LANG" ]]; then
  export LANG=en_US.UTF-8
fi

# Belt and braces: drop POSIX/C locale overrides inherited from the session.
for _lc in LC_ALL LC_CTYPE LC_COLLATE LC_NUMERIC LC_TIME LC_MONETARY \
           LC_MESSAGES LC_PAPER LC_NAME LC_ADDRESS LC_TELEPHONE \
           LC_MEASUREMENT LC_IDENTIFICATION; do
  [[ ${(P)_lc} == (POSIX|C) ]] && unset $_lc
done
unset _lc

# Less.
# -----
# Single source of truth for LESS (interactive shells + scripts).
# -i ignore-case  -s squeeze blank lines  -m medium prompt
# -W highlight first new line after a jump  -X no screen clear  -r raw control chars
export LESS='-ismWXr'

# Set the Less input preprocessor.
if (( $+commands[lesspipe.sh] )); then
  export LESSOPEN='| /usr/bin/env lesspipe.sh %s 2>&-'
fi

# Paths.
# ------
typeset -gU cdpath fpath mailpath manpath path
typeset -gUT INFOPATH infopath

# Set the the list of directories that cd searches.
cdpath=(
  $cdpath
)

# Set the list of directories that info searches for manuals.
infopath=(
  /usr/local/share/info
  /usr/share/info
  $infopath
)

# Set the list of directories that man searches for manuals.
manpath=(
  /usr/local/share/man
  /usr/share/man
  $manpath
)

for path_file in /etc/manpaths.d/*(.N); do
  manpath+=($(<$path_file))
done
unset path_file

# Set the list of directories that Zsh searches for programs.
path=(
  /usr/local/{bin,sbin}
  /usr/{bin,sbin}
  /{bin,sbin}
  $path
)

# Homebrew paths (macOS only)
if [[ "$OSTYPE" == darwin* ]]; then
  if [[ -d /opt/homebrew ]]; then
    path=(/opt/homebrew/bin /opt/homebrew/sbin $path)
  fi
  [[ -d /usr/local/opt/ruby/bin ]] && path=(/usr/local/opt/ruby/bin $path)
  [[ -d /opt/homebrew/opt/ruby/bin ]] && path=(/opt/homebrew/opt/ruby/bin $path)
fi

# Go installation paths
# macOS: Homebrew puts `go` on PATH automatically.
# Linux: the official tarball installs to /usr/local/go.
if [[ "$OSTYPE" == linux* ]] && [[ -x /usr/local/go/bin/go ]]; then
  export GOROOT=/usr/local/go
  path=(/usr/local/go/bin $path)
fi

for path_file in /etc/paths.d/*(.N); do
  path+=($(<$path_file))
done
unset path_file

# Editor: prefer nvim, then vim, then vi - first one found on $PATH wins.
for _ed in nvim vim vi; do
  if command -v "$_ed" > /dev/null 2>&1; then
    export EDITOR="$_ed" VISUAL="$_ed"
    break
  fi
done
unset _ed

# Temporary Files.
if [[ -d "$TMPDIR" ]]; then
  export TMPPREFIX="${TMPDIR%/}/zsh"
  if [[ ! -d "$TMPPREFIX" ]]; then
    mkdir -p "$TMPPREFIX"
  fi
fi

# Additional tool paths (only if they exist)
export PATH="$PATH:$HOME/.local/bin"
[[ -d "$HOME/.cabal/bin" ]] && export PATH="$PATH:$HOME/.cabal/bin"
[[ -d "$HOME/anaconda/bin" ]] && export PATH="$PATH:$HOME/anaconda/bin"
[[ -d "$HOME/.cargo" ]] && . "$HOME/.cargo/env"

# Node (nvm).
# -----------
# nvm itself (nvm.sh, completions) is lazy-loaded in .zshrc and is only
# available in interactive shells. Put the "default" version's bin dir on
# $PATH here so `node` also resolves in non-interactive shells (Claude Code
# and other tools spawn those). Resolving the alias is a file read + glob,
# not a full nvm init, so shell startup stays fast.
export NVM_DIR="$HOME/.nvm"

# Print the bin dir of the nvm default version, or nothing.
_nvm_default_bin() {
  local alias_value
  local -a versions

  [[ -s "$NVM_DIR/alias/default" ]] || return 1
  alias_value="${$(< "$NVM_DIR/alias/default")#v}"

  case "$alias_value" in
    # Concrete version, e.g. 22.11.0.
    *.*.*)
      versions=("$NVM_DIR"/versions/node/v${alias_value}(N))
      ;;
    # LTS alias, e.g. lts/* or lts/jod.
    lts/*)
      local lts_codename="${alias_value#lts/}"
      [[ "$lts_codename" == "*" ]] && [[ -r "$NVM_DIR/alias/lts/*" ]] && \
        lts_codename="$(< "$NVM_DIR/alias/lts/*")"
      [[ -r "$NVM_DIR/alias/lts/$lts_codename" ]] || return 1
      local lts_version="${$(< "$NVM_DIR/alias/lts/$lts_codename")#v}"
      versions=("$NVM_DIR"/versions/node/v${lts_version}(N))
      ;;
    # Symbolic aliases: node, stable.
    node|stable)
      versions=("$NVM_DIR"/versions/node/v*(nN))
      ;;
    # Major line, e.g. 22 or 22.x.
    *)
      versions=("$NVM_DIR"/versions/node/v${alias_value%%.*}.*(nN))
      ;;
  esac

  (( $#versions )) || return 1
  [[ -x "${versions[-1]}/bin/node" ]] && print -r -- "${versions[-1]}/bin"
}

if (( ! $+commands[node] )) && [[ -d "$NVM_DIR/versions/node" ]]; then
  _nvm_default_bin_dir="$(_nvm_default_bin)"
  [[ -n "$_nvm_default_bin_dir" ]] && path=("$_nvm_default_bin_dir" $path)
  unset _nvm_default_bin_dir
fi

