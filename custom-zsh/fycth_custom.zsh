POWERLEVEL9K_DISABLE_RPROMPT=true

export MANPAGER='less'
export LESS_TERMCAP_mb=$'\e[1;32m'
export LESS_TERMCAP_md=$'\e[1;32m'
export LESS_TERMCAP_me=$'\e[0m'
export LESS_TERMCAP_se=$'\e[0m'
export LESS_TERMCAP_so=$'\e[01;33m'

# OS detection
case "$OSTYPE" in
  darwin*)  OS_TYPE="macos" ;;
  linux*)   OS_TYPE="linux" ;;
  freebsd*|openbsd*|netbsd*) OS_TYPE="bsd" ;;
  *)        OS_TYPE="unknown" ;;
esac

# Homebrew prefix (macOS only)
if [[ "$OS_TYPE" == "macos" ]]; then
  if [[ -d /opt/homebrew ]]; then
    BREW_PREFIX="/opt/homebrew"
  elif [[ -d /usr/local/Cellar ]]; then
    BREW_PREFIX="/usr/local"
  fi
fi

# fj i [F]ind in [Journal]
# it searches for a term in journal files
# and all this with preview!
function fj() {
  if [ ! "$#" -gt 0 ]; then echo "Need a string to search for!"; return 1; fi
  rg --files-with-matches --no-messages "$1" ~/journal | fzf --preview "highlight -O ansi -l {} 2> /dev/null | rg --colors 'match:bg:yellow' --ignore-case --pretty --context 10 '$1' || rg --ignore-case --pretty --context 10 '$1' {}"
}

# top alias differs per OS
case "$OS_TYPE" in
  macos) alias top='/usr/bin/top -o cpu' ;;
  linux) alias top='top -o %CPU' ;;
esac

# Route vi/vim to the best installed editor (nvim > vim > vi), matching the
# EDITOR resolution in .zshenv. Drop the `vi` alias if you want real vi.
if (( $+commands[nvim] )); then
  alias vi=nvim vim=nvim
elif (( $+commands[vim] )); then
  alias vi=vim
fi

# `_` -> sudo is provided by oh-my-zsh's lib/misc.zsh; `please` is the
# spelled-out twin (the only unique line from the now-deleted custom misc.zsh).
alias please='sudo'

if [[ "$OS_TYPE" == "macos" ]]; then
  # Use GNU sed on macOS (brew install coreutils gnu-sed)
  (( $+commands[gsed] )) && alias sed=gsed

  # Use GNU cat on macOS (brew install coreutils gnu-sed)
  (( $+commands[gcat] )) && alias cat=gcat

  # Short-cuts for copy-paste.
  alias c='pbcopy'
  alias p='pbpaste'

  # Remove all items safely, to Trash (`brew install trash`).
  (( $+commands[trash] )) && alias rm='trash'

  # Case-insensitive pgrep that outputs full path.
  alias pgrep='pgrep -fli'

  # Lock current session and proceed to the login screen.
  alias lock='/System/Library/CoreServices/Menu\ Extras/User.menu/Contents/Resources/CGSession -suspend'

  # Sniff network info.
  alias sniff="sudo ngrep -d 'en1' -t '^(GET|POST) ' 'tcp and port 80'"

  export PATH="$PATH:${HOME}/dotfiles/bin"
elif [[ "$OS_TYPE" == "linux" ]]; then
  # Clipboard via xclip
  if (( $+commands[xclip] )); then
    alias pbcopy='xclip -selection clipboard'
    alias pbpaste='xclip -selection clipboard -o'
    alias c='xclip -selection clipboard'
    alias p='xclip -selection clipboard -o'
  fi

  # Process grep should output full paths to binaries.
  alias pgrep='pgrep -fl'
else
  # BSD and others
  alias pgrep='pgrep -fl'
fi

if [ -d "/usr/local/go/bin" ] && [[ ":$PATH:" != *":/usr/local/go/bin:"* ]]; then
    export PATH="$PATH:/usr/local/go/bin"
fi

# lsd is optional (see Makefile) - only override `ls` when it is installed.
(( $+commands[lsd] )) && alias ls=lsd

alias maven="command mvn"
function color_maven() {
    local BLUE="\x1b[0;34m"
    local RED="\x1b[0;31m"
    local GREEN="\x1b[0;32m"
    local YELLOW="\x1b[1;33m"
    local WHITE="\x1b[1;37m"
    local LIGHT_RED="\x1b[1;31m"
    local LIGHT_GREEN="\x1b[1;32m"
    local LIGHT_BLUE="\x1b[1;34m"
    local LIGHT_CYAN="\x1b[1;36m"
    local NO_COLOUR="\x1b[0m"
    maven $* | sed \
	-e "s/Tests run: \([^,]*\), Failures: \([^,]*\), Errors: \([^,]*\), Skipped: \([^,]*\)/${LIGHT_GREEN}Tests run: \1$NO_COLOUR, Failures: $RED\2$NO_COLOUR, Errors: $YELLOW\3$NO_COLOUR, Skipped: $LIGHT_BLUE\4$NO_COLOUR/g" \
	-e "s/\(\[\{0,1\}WARN\(ING\)\{0,1\}\]\{0,1\}.*\)/$YELLOW\1$NO_COLOUR/g" \
	-e "s/\(\[ERROR\].*\)/$RED\1$NO_COLOUR/g" \
	-e "s/\(\(BUILD \)\{0,1\}FAILURE.*\)/$RED\1$NO_COLOUR/g" \
	-e "s/\(\(BUILD \)\{0,1\}SUCCESS.*\)/$LIGHT_GREEN\1$NO_COLOUR/g" \
	-e "s/\(\[INFO\].*\)/$GREEN\1$NO_COLOUR/g"

	MAVEN_STATUS=$PIPESTATUS

	return $MAVEN_STATUS
}
alias mvn=color_maven

# Colorize docker's tabular read-only output via grc (https://github.com/garabik/grc).
# Interactive subcommands (run/exec/attach/logs -f) bypass grc so TTYs aren't broken.
# --colour=auto => no escape codes when piped, so `docker ps | grep` stays clean.
if (( $+commands[grc] )); then
  docker() {
    case "$1" in
      ps|images|image|network|info|version|history|search)
        grc --colour=auto docker "$@" ;;
      *)
        command docker "$@" ;;
    esac
  }
fi

# `python` means Python 3 in 2026 (Python 2 EOL since 2020); some distros ship
# only `python3`. Alias `python` -> `python3` when no `python` is on PATH.
if (( ! $+commands[python] )) && (( $+commands[python3] )); then
  alias python=python3
fi

# Pretty print json
alias json='python3 -m json.tool'

# Show man page in Preview.app (macOS only).
if [[ "$OS_TYPE" == "macos" ]]; then
  function manp {
    local page
    if (( $# > 0 )); then
      for page in "$@"; do
        man -t "$page" | open -f -a Preview
      done
    else
      print 'What manual page do you want?' >&2
    fi
  }
fi

function kp {
# mnemonic: [K]ill [P]rocess
# show output of "ps -ef", use [tab] to select one or multiple entries
# press [enter] to kill selected processes and go back to the process list.
# or press [escape] to go back to the process list. Press [escape] twice to exit completely.

  local pid=$(ps -ef | sed 1d | eval "fzf ${FZF_DEFAULT_OPTS} -m --header='[kill:process]'" | awk '{print $2}')

  if [ "x$pid" != "x" ]
  then
    echo $pid | xargs kill -${1:-9}
    kp
  fi
}

function fp {
# mnemonic: [F]ind [P]ath
# list directories in $PATH, press [enter] on an entry to list the executables inside.
# press [escape] to go back to directory listing, [escape] twice to exit completely

  local loc=$(echo $PATH | sed -e $'s/:/\\\n/g' | eval "fzf ${FZF_DEFAULT_OPTS} --header='[find:path]'")

  if [[ -d $loc ]]; then
    echo "$(rg --files $loc | rev | cut -d"/" -f1 | rev)" | eval "fzf ${FZF_DEFAULT_OPTS} --header='[find:exe] => ${loc}' >/dev/null"
    fp
  fi
}

# Find files and exec commands at them.
# $ find-exec .coffee cat | wc -l
# # => 9762
function find-exec() {
  find . -type f -iname "*${1:-}*" -exec "${2:-file}" '{}' \;
}

# Count code lines in some directory.
# $ loc py js css
# # => Lines of code for .py: 3781
# # => Lines of code for .js: 3354
# # => Lines of code for .css: 2970
# # => Total lines of code: 10105
function loc() {
  local total
  local firstletter
  local ext
  local lines
  total=0
  for ext in $@; do
    firstletter=$(echo $ext | cut -c1-1)
    if [[ $firstletter != "." ]]; then
      ext=".$ext"
    fi
    lines=`find-exec "*$ext" cat | wc -l`
    lines=${lines// /}
    total=$(($total + $lines))
    echo "Lines of code for ${fg[blue]}$ext${reset_color}: ${fg[green]}$lines${reset_color}"
  done
  echo "${fg[blue]}Total${reset_color} lines of code: ${fg[green]}$total${reset_color}"
}

# Show how much RAM application uses.
# $ ram safari
# # => safari uses 154.69 MBs of RAM.
function ram() {
  local sum
  local items
  local app="$1"
  if [ -z "$app" ]; then
    echo "First argument - pattern to grep from processes"
  else
    sum=0
    for i in `ps aux | grep -i "$app" | grep -v "grep" | awk '{print $6}'`; do
      sum=$(($i + $sum))
    done
    sum=$(echo "scale=2; $sum / 1024.0" | bc)
    if [[ $sum != "0" ]]; then
      echo "${fg[blue]}${app}${reset_color} uses ${fg[green]}${sum}${reset_color} MBs of RAM."
    else
      echo "There are no processes with pattern '${fg[blue]}${app}${reset_color}' are running."
    fi
  fi
}

# $ size dir1 file2.js
function size() {
  # du -sh "$@" 2>&1 | grep -v '^du:' | sort -nr
  du -shck "$@" | sort -rn | awk '
      function human(x) {
	  s="kMGTEPYZ";
	  while (x>=1000 && length(s)>1)
	      {x/=1024; s=substr(s,2)}
	  return int(x+0.5) substr(s,1,1)
      }
      {gsub(/^[0-9]+/, human($1)); print}'
}

# $ aes-enc file.zip
function aes-enc() {
  openssl enc -aes-256-cbc -e -in $1 -out "$1.aes"
}

# $ aes-dec file.zip.aes
function aes-dec() {
  openssl enc -aes-256-cbc -d -in $1 -out "${1%.*}"
}

# Converts a.mkv to a.m4v.
function mkv2mp4() {
  for file in "$@"; do
    ffmpeg -i $file -map 0 -c copy "${file%.*}.m4v"
  done
}

function mkv2mp4_1() {
  for file in "$@"; do
    ffmpeg -i $file -map 0:0 -map 0:1 -c copy -c:s mov_text "${file%.*}.m4v"
  done
}

function mkv2mp4_2() {
  for file in "$@"; do
    ffmpeg -i $file -map 0:0 -map 0:2 -c copy -c:s mov_text "${file%.*}.m4v"
  done
}

function mkv2mp4_3() {
  for file in "$@"; do
    ffmpeg -i $file -map 0:0 -map 0:3 -c copy -c:s mov_text "${file%.*}.m4v"
  done
}

# Load 8 cores at once.
function maxcpu() {
  dn=/dev/null
  yes > $dn & yes > $dn & yes > $dn & yes > $dn &
  yes > $dn & yes > $dn & yes > $dn & yes > $dn &
}

# show todos on a git repo
function todos() {
  (todo_list) | while IFS= read -r todo; do printf "%s\n" "$(file_path):$(line_number) $(line_author) $(message)"; done
}

function todo_list() {
  grep -InR 'TODO' ./* \
    --exclude-dir=node_modules \
    --exclude-dir=public \
    --exclude-dir=vendor \
    --exclude-dir=compiled \
    --exclude-dir=git-hooks
}

function line_author() {
  LINE=$(line_number "$todo")
  FILE=$(file_path "$todo")
  tput setaf 6
  printf "%s" "$(git log --pretty=format:"%cN" -s -L "$LINE","$LINE":"$FILE" | head -n 1)"
  tput sgr0
}

function file_path() {
  printf "%s" "$todo" | cut -d':' -f 1
}

function line_number() {
  printf "%s" "$todo" | cut -d':' -f 2
}

function message() {
  printf "%s" "$todo" | cut -d':' -f 3 | xargs
}
# end of todos

PATH="$PATH:${HOME}/.local/bin"

# GOPATH (OS-aware): clear any stale/inherited value first, then prefer
# `go env GOPATH`, falling back to the conventional default.
unset GOPATH
if (( $+commands[go] )); then
  GOPATH="$(go env GOPATH 2>/dev/null)"
fi
if [[ -z "$GOPATH" || "$GOPATH" != /* ]]; then
  case "$OS_TYPE" in
    macos|linux|bsd|*) GOPATH="${HOME}/go" ;;
  esac
fi
export GOPATH

[[ -d "$GOPATH" ]] || mkdir -p "$GOPATH"
PATH="$PATH:${GOPATH}/bin"
export PATH

if [[ "$OS_TYPE" == "macos" ]] && [ -f /usr/libexec/java_home ]; then
  export JAVA_HOME=$(/usr/libexec/java_home 2>/dev/null)
elif (( $+commands[java] )); then
  # Linux/BSD: derive JAVA_HOME from java binary path
  export JAVA_HOME="${${:-$(readlink -f $(command -v java))}:h:h}"
fi

if [[ "$OS_TYPE" == "macos" ]]; then
  function vlcplay() {
    /Applications/VLC.app/Contents/MacOS/VLC -v $1 &
  }
elif (( $+commands[vlc] )); then
  function vlcplay() {
    vlc -v $1 &
  }
fi

export LEDGER_FILE=~/.hledger/main.txt

# fd is optional (see Makefile) - only point fzf at it when it is installed.
(( $+commands[fd] )) && export FZF_DEFAULT_COMMAND='fd'

if (( $+commands[claude] )); then
  CLAUDE_CODE_ENVS_DIR="$HOME/.claude-code-envs"
  if [[ -d "$CLAUDE_CODE_ENVS_DIR" ]]; then
    for envfile in "$CLAUDE_CODE_ENVS_DIR"/*.env; do 
      [[ -e "$envfile" ]] || continue

      name="$(basename "$envfile" .env)"
      funcname="claude-$name"
      eval "
      $funcname() {
        (
          source \"$envfile\"
          claude \"\$@\"
        )
      }
      "
    done
  fi
fi

if [[ -f "$HOME/.env.local" ]]; then
  source "$HOME/.env.local"
fi

