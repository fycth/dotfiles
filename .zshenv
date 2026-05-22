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
if [[ -z "$LANG" ]]; then
  eval "$(locale)"
fi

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

