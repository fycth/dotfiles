# Dotfiles Makefile - Cross-platform (macOS/Linux/NetBSD)
# Re-entrant: safe to run multiple times

SHELL := /bin/sh
DOTFILES := $(PWD)
HOME_DIR := $(HOME)
BIN_DIR := $(HOME_DIR)/.local/bin

# Colors for output
RED := \033[0;31m
GREEN := \033[0;32m
YELLOW := \033[0;33m
BLUE := \033[0;34m
GRAY := \033[0;90m
NC := \033[0m # No Color

# Git repositories to clone
OH_MY_ZSH_REPO := https://github.com/ohmyzsh/ohmyzsh.git
OH_MY_ZSH_DIR := $(HOME_DIR)/.oh-my-zsh

P10K_REPO := https://github.com/romkatv/powerlevel10k.git
P10K_DIR := $(DOTFILES)/custom-zsh/themes/powerlevel10k

# NetBSD gitstatusd: powerlevel10k bundles gitstatus but ships no prebuilt
# gitstatusd for NetBSD, and its plugin launch path is broken there. We keep a
# locally built daemon plus a small plugin patch, installed only on NetBSD.
GITSTATUS_DAEMON := $(P10K_DIR)/gitstatus/usrbin/gitstatusd
GITSTATUS_PLUGIN := $(P10K_DIR)/gitstatus/gitstatus.plugin.zsh
GITSTATUS_PATCH := $(DOTFILES)/cfg/gitstatus-netbsd.patch

ZSH_COMPLETIONS_REPO := https://github.com/zsh-users/zsh-completions.git
ZSH_COMPLETIONS_DIR := $(DOTFILES)/custom-zsh/plugins/zsh-completions

ZSH_SYNTAX_REPO := https://github.com/zsh-users/zsh-syntax-highlighting.git
ZSH_SYNTAX_DIR := $(DOTFILES)/custom-zsh/plugins/zsh-syntax-highlighting

# Files to symlink (format: file:dependency, dependency checked via command -v)
SYMLINKS := \
	.zshrc:zsh \
	.zshenv:zsh \
	.gitconfig:git \
	.gitignore_global:git \
	.gitmessage:git \
	.sbclrc:sbcl \
	.Xresources:xrdb \
	.ctwmrc:ctwm

# Directories to symlink (format: dir:dependency)
DIR_SYMLINKS := \
	.emacs.d:emacs \
	.config/nvim:nvim \
	.config/ghostty:ghostty

# Go tools to install via `go install` (format: binary:package)
GO_TOOLS := \
	gopls:golang.org/x/tools/gopls@latest

# Scripts that are installed by `make setup-backup` instead of by `make
# install`. The dotfiles are shared across machines; the backup system must
# only exist on the machine it was deliberately set up on. `bin-scripts` and
# `clean` skip these by name.
OPTIN_SCRIPTS := backup

# Scripts that only make sense when an optional tool is installed (format:
# name:dependency). `bin-scripts` skips them when the dependency is absent.
SCRIPT_DEPS := \
	ctwm-session:ctwm \
	ctwm-status:ctwm

# Maple Mono font - used by the Emacs config (family "Maple Mono") and the
# Ghostty config (family "Maple Mono NF"). Both static TTF builds are pulled
# from the GitHub release zips below.
MAPLE_REPO := subframe7536/maple-font

# Quicklisp - Common Lisp library manager, bootstrapped into ~/.local/opt.
# Implementations are probed in order; the first one found is used.
QUICKLISP_DIR := $(HOME_DIR)/.local/opt/quicklisp
QUICKLISP_URL := https://beta.quicklisp.org/quicklisp.lisp
LISP_IMPLS := sbcl ccl ecl clisp abcl clasp

.PHONY: all install check clean update help deps symlinks bin-scripts go-tools emacs-grammars emacs-grammars-force test-emacs quicklisp fonts check-fonts claude wscons check-wscons gitstatus check-gitstatus tumbleweed setup-backup clean-backup

all: install

help:
	@echo "Dotfiles Management"
	@echo ""
	@echo "Usage:"
	@echo "  make install  - Install everything (deps + symlinks)"
	@echo "  make check    - Check what's installed vs missing"
	@echo "  make deps     - Clone git dependencies only"
	@echo "  make symlinks - Create symlinks only"
	@echo "  make bin-scripts - Link bin/*.sh into ~/.local/bin"
	@echo "  make go-tools - Install Go tools (gopls, etc.) if Go is present"
	@echo "  make emacs-grammars - Install missing Emacs tree-sitter grammars if Emacs is present"
	@echo "  make emacs-grammars-force - Rebuild all Emacs tree-sitter grammars"
	@echo "  make test-emacs - Run the Emacs Lisp test suite (ERT)"
	@echo "  make quicklisp - Install Quicklisp if a Common Lisp implementation and curl are present"
	@echo "  make fonts    - Install the Maple Mono font if it's missing"
	@echo "  make claude   - Link Claude Code config if claude is installed"
	@echo "  make wscons   - Install NetBSD console font config (NetBSD + doas only)"
	@echo "  make gitstatus - Install NetBSD gitstatusd + plugin patch (NetBSD only)"
	@echo "  make tumbleweed - Install Tumbleweed ctwm session configs (openSUSE only)"
	@echo "  make update   - Update git-cloned dependencies"
	@echo "  make clean    - Remove symlinks (keeps cloned repos)"
	@echo ""
	@echo "  make setup-backup - Install the restic backup system (opt-in, NOT part of install)"
	@echo "  make clean-backup - Remove the backup system's links"
	@echo ""

install: deps symlinks bin-scripts go-tools emacs-grammars quicklisp fonts claude wscons tumbleweed
	@echo ""
	@printf '%b\n' "$(GREEN)✓ Installation complete!$(NC)"
	@echo ""
	@$(MAKE) check-tools

# Clone git dependencies
deps: $(OH_MY_ZSH_DIR) $(P10K_DIR) $(ZSH_COMPLETIONS_DIR) $(ZSH_SYNTAX_DIR) gitstatus

$(OH_MY_ZSH_DIR):
	@printf '%b\n' "$(BLUE)Cloning oh-my-zsh...$(NC)"
	@git clone --depth=1 $(OH_MY_ZSH_REPO) $@

$(P10K_DIR):
	@printf '%b\n' "$(BLUE)Cloning powerlevel10k...$(NC)"
	@mkdir -p $$(dirname "$@")
	@git clone --depth=1 $(P10K_REPO) $@

$(ZSH_COMPLETIONS_DIR):
	@printf '%b\n' "$(BLUE)Cloning zsh-completions...$(NC)"
	@mkdir -p $$(dirname "$@")
	@git clone --depth=1 $(ZSH_COMPLETIONS_REPO) $@

$(ZSH_SYNTAX_DIR):
	@printf '%b\n' "$(BLUE)Cloning zsh-syntax-highlighting...$(NC)"
	@mkdir -p $$(dirname "$@")
	@git clone --depth=1 $(ZSH_SYNTAX_REPO) $@

# NetBSD: install a prebuilt gitstatusd and patch the plugin so git status
# works in powerlevel10k. No-op on other platforms.
gitstatus: $(P10K_DIR)
	@printf '%b\n' "$(BLUE)NetBSD gitstatus...$(NC)"
	@if [ "$$(uname -s)" != "NetBSD" ]; then \
		printf '%b\n' "  $(GRAY)○ not NetBSD - skipping (NetBSD-only)$(NC)"; \
	elif [ ! -f "$(DOTFILES)/bin/gitstatusd" ]; then \
		printf '%b\n' "  $(RED)✗ bin/gitstatusd missing$(NC)"; \
	elif [ ! -f "$(GITSTATUS_PATCH)" ]; then \
		printf '%b\n' "  $(RED)✗ $(GITSTATUS_PATCH) missing$(NC)"; \
	else \
		if [ -x "$(GITSTATUS_DAEMON)" ]; then \
			printf '%b\n' "  $(YELLOW)↷ gitstatusd (already installed)$(NC)"; \
		else \
			mkdir -p "$$(dirname "$(GITSTATUS_DAEMON)")"; \
			cp "$(DOTFILES)/bin/gitstatusd" "$(GITSTATUS_DAEMON)"; \
			chmod +x "$(GITSTATUS_DAEMON)"; \
			printf '%b\n' "  $(GREEN)✓ gitstatusd$(NC)"; \
		fi; \
		if grep -Fq '$$OSTYPE == netbsd*' "$(GITSTATUS_PLUGIN)"; then \
			printf '%b\n' "  $(YELLOW)↷ gitstatus.plugin.zsh (already patched)$(NC)"; \
		elif patch -d "$(P10K_DIR)" -p1 --forward < "$(GITSTATUS_PATCH)" >/dev/null 2>&1; then \
			rm -f "$(GITSTATUS_PLUGIN).zwc"; \
			printf '%b\n' "  $(GREEN)✓ gitstatus.plugin.zsh patched$(NC)"; \
		else \
			printf '%b\n' "  $(RED)✗ failed to patch gitstatus.plugin.zsh (rebase against upstream)$(NC)"; \
		fi; \
	fi

# Create symlinks
symlinks:
	@printf '%b\n' "$(BLUE)Creating symlinks...$(NC)"
	@# Regular file symlinks
	@for entry in $(SYMLINKS); do \
		file="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$file" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			printf '%b\n' "  $(GRAY)○ $$file ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		src="$(DOTFILES)/$$file"; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -e "$$src" ]; then \
			if [ -L "$$dst" ]; then \
				printf '%b\n' "  $(YELLOW)↷ $$file (already linked)$(NC)"; \
			elif [ -e "$$dst" ]; then \
				printf '%b\n' "  $(RED)✗ $$file (exists, skipping - backup manually)$(NC)"; \
			else \
				ln -s "$$src" "$$dst"; \
				printf '%b\n' "  $(GREEN)✓ $$file$(NC)"; \
			fi \
		fi \
	done
	@# Directory symlinks
	@for entry in $(DIR_SYMLINKS); do \
		dir="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$dir" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			printf '%b\n' "  $(GRAY)○ $$dir ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		src="$(DOTFILES)/$$dir"; \
		dst="$(HOME_DIR)/$$dir"; \
		parent_dir=$$(dirname "$$dst"); \
		if [ -e "$$src" ]; then \
			mkdir -p "$$parent_dir"; \
			if [ -L "$$dst" ]; then \
				printf '%b\n' "  $(YELLOW)↷ $$dir (already linked)$(NC)"; \
			elif [ -e "$$dst" ]; then \
				printf '%b\n' "  $(RED)✗ $$dir (exists, skipping - backup manually)$(NC)"; \
			else \
				ln -s "$$src" "$$dst"; \
				printf '%b\n' "  $(GREEN)✓ $$dir$(NC)"; \
			fi \
		fi \
	done
	@# Dotfiles directory symlink (for ZSH_CUSTOM)
	@if [ "$(DOTFILES)" != "$(HOME_DIR)/dotfiles" ]; then \
		if [ -L "$(HOME_DIR)/dotfiles" ]; then \
			printf '%b\n' "  $(YELLOW)↷ ~/dotfiles (already linked)$(NC)"; \
		elif [ -e "$(HOME_DIR)/dotfiles" ]; then \
			printf '%b\n' "  $(RED)✗ ~/dotfiles (exists, skipping)$(NC)"; \
		else \
			ln -s "$(DOTFILES)" "$(HOME_DIR)/dotfiles"; \
			printf '%b\n' "  $(GREEN)✓ ~/dotfiles -> $(DOTFILES)$(NC)"; \
		fi \
	fi

# Link custom scripts: bin/<name>.sh -> ~/.local/bin/<name> (suffix dropped).
# The source gets +x since symlink executability comes from the target.
bin-scripts:
	@printf '%b\n' "$(BLUE)Custom scripts...$(NC)"
	@mkdir -p "$(BIN_DIR)"
	@for script in "$(DOTFILES)"/bin/*.sh; do \
		[ -e "$$script" ] || continue; \
		name="$${script##*/}"; \
		name="$${name%.sh}"; \
		case " $(OPTIN_SCRIPTS) " in *" $$name "*) \
			printf '%b\n' "  $(GRAY)○ $$name (opt-in - run: make setup-backup)$(NC)"; \
			continue;; \
		esac; \
		dep=""; \
		for entry in $(SCRIPT_DEPS); do \
			case "$${entry%%:*}" in "$$name") dep="$${entry#*:}";; esac; \
		done; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			printf '%b\n' "  $(GRAY)○ $$name ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		dst="$(BIN_DIR)/$$name"; \
		chmod +x "$$script"; \
		if [ -L "$$dst" ]; then \
			printf '%b\n' "  $(YELLOW)↷ $$name (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			printf '%b\n' "  $(RED)✗ $$name (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$script" "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ $$name$(NC)"; \
		fi \
	done

# Tumbleweed ctwm session configs (openSUSE Tumbleweed only)
tumbleweed:
	@printf '%b\n' "$(BLUE)Tumbleweed ctwm session...$(NC)"
	@if [ ! -f /etc/os-release ] || ! grep -q '^ID="opensuse-tumbleweed"' /etc/os-release; then \
		printf '%b\n' "  $(GRAY)○ not openSUSE Tumbleweed - skipping$(NC)"; \
	else \
		sh "$(DOTFILES)/tumbleweed/persist-config.sh"; \
	fi

# Install Go tools (gopls, etc.) via `go install` - skipped if Go is absent
go-tools:
	@printf '%b\n' "$(BLUE)Go tools...$(NC)"
	@if ! command -v go >/dev/null 2>&1; then \
		printf '%b\n' "  $(GRAY)○ Go not installed - skipping (see https://go.dev/dl/)$(NC)"; \
	else \
		gobin="$$(go env GOBIN)"; \
		[ -z "$$gobin" ] && gobin="$$(go env GOPATH)/bin"; \
		for entry in $(GO_TOOLS); do \
			tool="$${entry%%:*}"; \
			pkg="$${entry#*:}"; \
			if command -v "$$tool" >/dev/null 2>&1 || [ -x "$$gobin/$$tool" ]; then \
				printf '%b\n' "  $(YELLOW)↷ $$tool (already installed)$(NC)"; \
			else \
				printf '%b\n' "  $(BLUE)Installing $$tool...$(NC)"; \
				if go install "$$pkg"; then \
					printf '%b\n' "  $(GREEN)✓ $$tool$(NC)"; \
				else \
					printf '%b\n' "  $(RED)✗ $$tool (install failed)$(NC)"; \
				fi; \
			fi; \
		done; \
	fi

# Install Emacs tree-sitter grammars - skipped if Emacs is absent.
# Delegates to `my/treesit-install-missing' in .emacs.d/config/treesitter.el,
# the same function Emacs runs to self-heal on startup.
#   emacs-grammars       - build only grammars that are missing
#   emacs-grammars-force - rebuild all (use after changing a pinned revision)
emacs-grammars emacs-grammars-force:
	@printf '%b\n' "$(BLUE)Emacs tree-sitter grammars...$(NC)"
	@if ! command -v emacs >/dev/null 2>&1; then \
		printf '%b\n' "  $(GRAY)○ Emacs not installed - skipping$(NC)"; \
	elif ! command -v git >/dev/null 2>&1; then \
		printf '%b\n' "  $(YELLOW)○ git required to build grammars - skipping$(NC)"; \
	else \
		ts_args="t"; \
		case "$@" in *-force) ts_args="t t";; esac; \
		emacs --batch \
		      -l "$(DOTFILES)/.emacs.d/config/treesitter.el" \
		      --eval "(my/treesit-install-missing $$ts_args)" 2>&1 \
		  | sed 's/^/  /'; \
	fi

# Run the Emacs Lisp test suite (ERT) - skipped if Emacs is absent.
test-emacs:
	@printf '%b\n' "$(BLUE)Emacs tests...$(NC)"
	@if ! command -v emacs >/dev/null 2>&1; then \
		printf '%b\n' "  $(GRAY)○ Emacs not installed - skipping$(NC)"; \
	else \
		tmp=$$(mktemp "$${TMPDIR:-/tmp}/emacs-test.XXXXXX") || exit 1; \
		emacs -Q --batch \
		      -l "$(DOTFILES)/.emacs.d/tests/markdown-move-test.el" \
		      -l "$(DOTFILES)/.emacs.d/tests/cpp-test.el" \
		      -l "$(DOTFILES)/.emacs.d/tests/rust-test.el" \
		      -l "$(DOTFILES)/.emacs.d/tests/startup-test.el" \
		      -l "$(DOTFILES)/.emacs.d/tests/theme-test.el" \
		      -f ert-run-tests-batch-and-exit > "$$tmp" 2>&1; \
		rc=$$?; \
		sed 's/^/  /' "$$tmp"; \
		rm -f "$$tmp"; \
		exit $$rc; \
	fi

# Install Quicklisp into ~/.local/opt/quicklisp - skipped if already installed,
# if no Common Lisp implementation is found, or if curl is missing. Uses the
# first available implementation in priority order.
quicklisp:
	@printf '%b\n' "$(BLUE)Quicklisp...$(NC)"
	@lisp=""; \
	for impl in $(LISP_IMPLS); do \
		if command -v "$$impl" >/dev/null 2>&1; then \
			lisp="$$impl"; \
			break; \
		fi; \
	done; \
	if [ -z "$$lisp" ]; then \
		printf '%b\n' "  $(GRAY)○ Common Lisp not installed - skipping (install sbcl, ecl, clisp, ccl, abcl, or clasp)$(NC)"; \
	elif [ -f "$(QUICKLISP_DIR)/setup.lisp" ]; then \
		printf '%b\n' "  $(YELLOW)↷ quicklisp (already installed)$(NC)"; \
	elif ! command -v curl >/dev/null 2>&1; then \
		printf '%b\n' "  $(GRAY)○ quicklisp (needs curl - skipping)$(NC)"; \
	else \
		printf '%b\n' "  $(BLUE)Installing quicklisp with $$lisp...$(NC)"; \
		tmp="$$(mktemp -d "$${TMPDIR:-/tmp}/quicklisp.XXXXXX")" || { \
			printf '%b\n' "  $(RED)✗ quicklisp (could not create temp dir)$(NC)"; \
			exit 1; \
		}; \
		mkdir -p "$$(dirname "$(QUICKLISP_DIR)")"; \
		install_form='(quicklisp-quickstart:install :path "$(QUICKLISP_DIR)/")'; \
		if curl -fsSL "$(QUICKLISP_URL)" -o "$$tmp/quicklisp.lisp"; then \
			set --; \
			case "$$lisp" in \
				sbcl) \
					set -- --no-sysinit --no-userinit --non-interactive \
						--load "$$tmp/quicklisp.lisp" --eval "$$install_form" ;; \
				ccl) \
					set -- --batch --no-init --load "$$tmp/quicklisp.lisp" \
						--eval "$$install_form" --eval "(ccl:quit)" ;; \
				ecl) \
					set -- --norc --load "$$tmp/quicklisp.lisp" \
						--eval "(progn $$install_form (ext:quit))" ;; \
				clisp) \
					set -- -q -norc -i "$$tmp/quicklisp.lisp" \
						-x "$$install_form" ;; \
				abcl) \
					set -- --noinform --noinit --batch \
						--load "$$tmp/quicklisp.lisp" --eval "$$install_form" ;; \
				clasp) \
					set -- --noinform --norc --non-interactive \
						--load "$$tmp/quicklisp.lisp" --eval "$$install_form" ;; \
			esac; \
			if "$$lisp" "$$@"; then \
				printf '%b\n' "  $(GREEN)✓ quicklisp$(NC)"; \
			else \
				printf '%b\n' "  $(RED)✗ quicklisp (install failed)$(NC)"; \
			fi; \
		else \
			printf '%b\n' "  $(RED)✗ quicklisp (download failed: $(QUICKLISP_URL))$(NC)"; \
		fi; \
		rm -rf "$$tmp"; \
	fi

# Install the Maple Mono font from GitHub releases - skipped per-variant if it
# is already installed, or entirely if curl/unzip are missing. Re-entrant.
# Installs two families: "Maple Mono" (used by Emacs) and "Maple Mono NF" (used
# by Ghostty). TTFs land in ~/Library/Fonts on macOS and
# ~/.local/share/fonts on Linux/NetBSD.
fonts:
	@printf '%b\n' "$(BLUE)Fonts...$(NC)"
	@font_dir="$(HOME_DIR)/.local/share/fonts"; \
	if [ "$$(uname -s)" = "Darwin" ]; then font_dir="$(HOME_DIR)/Library/Fonts"; fi; \
	mkdir -p "$$font_dir"; \
	have_font() { \
		if command -v fc-list >/dev/null 2>&1; then \
			fc-list : family 2>/dev/null | tr ',' '\n' | grep -Fxq "$$1"; \
		elif [ "$$1" = "Maple Mono NF" ]; then \
			ls "$$font_dir"/MapleMono-NF-*.ttf >/dev/null 2>&1; \
		else \
			ls "$$font_dir"/MapleMono-*.ttf 2>/dev/null | grep -vq -- '-NF-'; \
		fi; \
	}; \
	install_font() { \
		name="$$1"; asset="$$2"; \
		if have_font "$$name"; then \
			printf '%b\n' "  $(YELLOW)↷ $$name (already installed)$(NC)"; \
			return 0; \
		fi; \
		if ! command -v curl >/dev/null 2>&1 || ! command -v unzip >/dev/null 2>&1; then \
			printf '%b\n' "  $(GRAY)○ $$name (needs curl + unzip - skipping)$(NC)"; \
			return 0; \
		fi; \
		printf '%b\n' "  $(BLUE)Installing $$name...$(NC)"; \
		tmp="$$(mktemp -d "$${TMPDIR:-/tmp}/maple.XXXXXX")"; \
		url="https://github.com/$(MAPLE_REPO)/releases/latest/download/$$asset"; \
		if curl -fsSL "$$url" -o "$$tmp/font.zip" && unzip -qo "$$tmp/font.zip" -d "$$tmp/ttf"; then \
			find "$$tmp/ttf" -name '*.ttf' -exec cp {} "$$font_dir/" \; ; \
			printf '%b\n' "  $(GREEN)✓ $$name$(NC)"; \
		else \
			printf '%b\n' "  $(RED)✗ $$name (download failed: $$url)$(NC)"; \
		fi; \
		rm -rf "$$tmp"; \
	}; \
	install_font "Maple Mono" "MapleMono-TTF.zip"; \
	install_font "Maple Mono NF" "MapleMono-NF.zip"; \
	if [ "$$(uname -s)" != "Darwin" ] && command -v fc-cache >/dev/null 2>&1; then \
		fc-cache -f "$$font_dir" >/dev/null 2>&1; \
		printf '%b\n' "  $(GRAY)font cache refreshed$(NC)"; \
	fi

# Report Maple Mono font status without installing anything (used by `check`).
check-fonts:
	@printf '%b\n' "$(BLUE)Fonts:$(NC)"
	@font_dir="$(HOME_DIR)/.local/share/fonts"; \
	if [ "$$(uname -s)" = "Darwin" ]; then font_dir="$(HOME_DIR)/Library/Fonts"; fi; \
	have_font() { \
		if command -v fc-list >/dev/null 2>&1; then \
			fc-list : family 2>/dev/null | tr ',' '\n' | grep -Fxq "$$1"; \
		elif [ "$$1" = "Maple Mono NF" ]; then \
			ls "$$font_dir"/MapleMono-NF-*.ttf >/dev/null 2>&1; \
		else \
			ls "$$font_dir"/MapleMono-*.ttf 2>/dev/null | grep -vq -- '-NF-'; \
		fi; \
	}; \
	for name in "Maple Mono" "Maple Mono NF"; do \
		if have_font "$$name"; then \
			printf '%b\n' "  $(GREEN)✓$(NC) $$name"; \
		else \
			printf '%b\n' "  $(YELLOW)○$(NC) $$name (run: make fonts)"; \
		fi; \
	done

# Install the NetBSD wscons console font config. On NetBSD with doas it copies
# cfg/wscons.conf to /etc/wscons.conf (backing up any existing file to .bak and
# skipping the copy when already identical). On other systems, or without doas,
# it reports the step as recommended instead.
wscons:
	@printf '%b\n' "$(BLUE)NetBSD console font (wscons)...$(NC)"
	@src="$(DOTFILES)/cfg/wscons.conf"; \
	if [ "$$(uname -s)" != "NetBSD" ]; then \
		printf '%b\n' "  $(GRAY)○ not NetBSD - skipping (NetBSD-only)$(NC)"; \
	elif [ ! -f "$$src" ]; then \
		printf '%b\n' "  $(RED)✗ $$src missing$(NC)"; \
	elif ! command -v doas >/dev/null 2>&1; then \
		printf '%b\n' "  $(YELLOW)○ doas not found - recommended: copy as root$(NC)"; \
		printf '%b\n' "    $(GRAY)$$src -> /etc/wscons.conf$(NC)"; \
	elif [ -f /etc/wscons.conf ] && cmp -s "$$src" /etc/wscons.conf; then \
		printf '%b\n' "  $(YELLOW)↷ /etc/wscons.conf (already up to date)$(NC)"; \
	else \
		if [ -f /etc/wscons.conf ]; then \
			doas cp /etc/wscons.conf /etc/wscons.conf.bak; \
			printf '%b\n' "  $(YELLOW)backed up -> /etc/wscons.conf.bak$(NC)"; \
		fi; \
		doas install -m 0644 -o root -g wheel "$$src" /etc/wscons.conf; \
		printf '%b\n' "  $(GREEN)✓ /etc/wscons.conf (Spleen 8x16, 160x50)$(NC)"; \
		printf '%b\n' "  $(GRAY)applies at next boot (or: doas /etc/rc.d/wscons restart)$(NC)"; \
	fi

# Report wscons config status (used by `check`); never modifies anything.
check-wscons:
	@printf '%b\n' "$(BLUE)NetBSD console font (wscons):$(NC)"
	@src="$(DOTFILES)/cfg/wscons.conf"; \
	if [ "$$(uname -s)" != "NetBSD" ]; then \
		printf '%b\n' "  $(GRAY)○$(NC) not NetBSD - skipped"; \
	elif [ ! -f "$$src" ]; then \
		printf '%b\n' "  $(RED)✗$(NC) cfg/wscons.conf missing"; \
	elif [ -f /etc/wscons.conf ] && cmp -s "$$src" /etc/wscons.conf; then \
		printf '%b\n' "  $(GREEN)✓$(NC) /etc/wscons.conf up to date"; \
	elif command -v doas >/dev/null 2>&1; then \
		printf '%b\n' "  $(YELLOW)!$(NC) /etc/wscons.conf out of date (run: make wscons)"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) doas missing - copy cfg/wscons.conf to /etc/wscons.conf as root"; \
	fi

# Report NetBSD gitstatus status (used by `check`); never modifies anything.
check-gitstatus:
	@printf '%b\n' "$(BLUE)NetBSD gitstatus:$(NC)"
	@if [ "$$(uname -s)" != "NetBSD" ]; then \
		printf '%b\n' "  $(GRAY)○$(NC) not NetBSD - skipped"; \
	elif [ ! -d "$(P10K_DIR)" ]; then \
		printf '%b\n' "  $(RED)✗$(NC) powerlevel10k missing (run: make deps)"; \
	elif [ -x "$(GITSTATUS_DAEMON)" ] && grep -Fq '$$OSTYPE == netbsd*' "$(GITSTATUS_PLUGIN)"; then \
		printf '%b\n' "  $(GREEN)✓$(NC) gitstatusd installed and plugin patched"; \
	else \
		printf '%b\n' "  $(YELLOW)!$(NC) gitstatus not ready (run: make gitstatus)"; \
	fi

# Symlink Claude Code config - skipped entirely if claude is not installed.
# Links claude-code/ -> ~/.claude-code and claude-settings.json ->
# ~/.claude/settings.json (the settings symlink is force-refreshed to keep
# this repo as the source of truth).
claude:
	@printf '%b\n' "$(BLUE)Claude Code config...$(NC)"
	@if ! command -v claude >/dev/null 2>&1; then \
		printf '%b\n' "  $(GRAY)○ claude not installed - skipping$(NC)"; \
	else \
		src_dir="$(DOTFILES)/claude-code"; \
		dst_dir="$(HOME_DIR)/.claude-code"; \
		if [ -L "$$dst_dir" ] && [ "$$(readlink "$$dst_dir")" = "$$src_dir" ]; then \
			printf '%b\n' "  $(YELLOW)↷ ~/.claude-code (already linked)$(NC)"; \
		elif [ -e "$$dst_dir" ] && [ ! -L "$$dst_dir" ]; then \
			printf '%b\n' "  $(RED)✗ ~/.claude-code (exists, skipping - backup manually)$(NC)"; \
		else \
			rm -f "$$dst_dir"; \
			ln -s "$$src_dir" "$$dst_dir"; \
			printf '%b\n' "  $(GREEN)✓ ~/.claude-code$(NC)"; \
		fi; \
		src_file="$(DOTFILES)/claude-settings.json"; \
		dst_file="$(HOME_DIR)/.claude/settings.json"; \
		mkdir -p "$(HOME_DIR)/.claude"; \
		if [ -L "$$dst_file" ] && [ "$$(readlink "$$dst_file")" = "$$src_file" ]; then \
			printf '%b\n' "  $(YELLOW)↷ ~/.claude/settings.json (already linked)$(NC)"; \
		else \
			ln -sf "$$src_file" "$$dst_file"; \
			printf '%b\n' "  $(GREEN)✓ ~/.claude/settings.json$(NC)"; \
		fi; \
	fi

# ---------------------------------------------------------------------------
# Restic backup (opt-in)
#
# Deliberately NOT a dependency of `install`. The dotfiles are shared across
# machines, and a backup system that enables itself on every laptop is a
# liability: it would try to reach a repository the machine has no key for and
# fire failure notifications on a schedule nobody asked for. Run this target
# explicitly, on the machine that should be backed up.
#
# Creates: ~/.local/etc/backup*.{conf,txt}
#          ~/.config/systemd/user/backup*.{service,timer}
#          ~/.local/bin/backup
# ---------------------------------------------------------------------------
BACKUP_ETC_DIR  := $(HOME_DIR)/.local/etc
BACKUP_UNIT_DIR := $(HOME_DIR)/.config/systemd/user

setup-backup:
	@printf '%b\n' "$(BLUE)Backup setup...$(NC)"
	@mkdir -p "$(BACKUP_ETC_DIR)" "$(BACKUP_UNIT_DIR)" "$(BIN_DIR)"
	@# Policy files -> ~/.local/etc. The repo is the source of truth; these
	@# are symlinks, so editing either side edits both.
	@for f in "$(DOTFILES)"/cfg/backup.conf "$(DOTFILES)"/cfg/backup-include.txt "$(DOTFILES)"/cfg/backup-exclude.txt; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_ETC_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			printf '%b\n' "  $(YELLOW)↷ ~/.local/etc/$${f##*/} (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			printf '%b\n' "  $(RED)✗ ~/.local/etc/$${f##*/} (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$f" "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ ~/.local/etc/$${f##*/}$(NC)"; \
		fi \
	done
	@# systemd user units -> ~/.config/systemd/user
	@for f in "$(DOTFILES)"/cfg/systemd/*.service "$(DOTFILES)"/cfg/systemd/*.timer; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_UNIT_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			printf '%b\n' "  $(YELLOW)↷ ~/.config/systemd/user/$${f##*/} (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			printf '%b\n' "  $(RED)✗ ~/.config/systemd/user/$${f##*/} (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$f" "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ ~/.config/systemd/user/$${f##*/}$(NC)"; \
		fi \
	done
	@# The script itself, linked here rather than by bin-scripts so it only
	@# lands on a machine that asked for it.
	@chmod +x "$(DOTFILES)/bin/backup.sh"
	@dst="$(BIN_DIR)/backup"; \
	 if [ -L "$$dst" ]; then \
		printf '%b\n' "  $(YELLOW)↷ ~/.local/bin/backup (already linked)$(NC)"; \
	 elif [ -e "$$dst" ]; then \
		printf '%b\n' "  $(RED)✗ ~/.local/bin/backup (exists, skipping - backup manually)$(NC)"; \
	 else \
		ln -s "$(DOTFILES)/bin/backup.sh" "$$dst"; \
		printf '%b\n' "  $(GREEN)✓ ~/.local/bin/backup$(NC)"; \
	 fi
	@echo ""
	@printf '%b\n' "$(BLUE)Next steps:$(NC)"
	@printf '%b\n' "  $(GRAY)1. Put BACKUP_REPO, BACKUP_HOST, RESTIC_PASSWORD, AWS_ACCESS_KEY_ID,$(NC)"
	@printf '%b\n' "  $(GRAY)   AWS_SECRET_ACCESS_KEY and AWS_DEFAULT_REGION in ~/.env.local,$(NC)"
	@printf '%b\n' "  $(GRAY)   then: chmod 600 ~/.env.local$(NC)"
	@printf '%b\n' "  $(GRAY)2. backup init                            # create the repository, once ever$(NC)"
	@printf '%b\n' "  $(GRAY)3. backup                                 # first run - takes hours, watch it$(NC)"
	@printf '%b\n' "  $(GRAY)4. systemctl --user daemon-reload$(NC)"
	@printf '%b\n' "  $(GRAY)5. systemctl --user enable --now backup.timer backup-maintain.timer$(NC)"
	@printf '%b\n' "  $(GRAY)6. Read cfg/backup-restore.md BEFORE you need it.$(NC)"

# Inverse of setup-backup. Note that removing the unit symlinks does not stop
# an already-enabled timer -- systemd keeps trying to start a unit whose file
# has disappeared. Disable it first.
clean-backup:
	@printf '%b\n' "$(BLUE)Removing backup links...$(NC)"
	@printf '%b\n' "  $(YELLOW)If the timers are enabled, stop them first:$(NC)"
	@printf '%b\n' "  $(GRAY)  systemctl --user disable --now backup.timer backup-maintain.timer$(NC)"
	@for f in "$(DOTFILES)"/cfg/backup.conf "$(DOTFILES)"/cfg/backup-include.txt "$(DOTFILES)"/cfg/backup-exclude.txt; do \
		dst="$(BACKUP_ETC_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ Removed ~/.local/etc/$${f##*/}$(NC)"; \
		fi \
	done
	@for f in "$(DOTFILES)"/cfg/systemd/*.service "$(DOTFILES)"/cfg/systemd/*.timer; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_UNIT_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ Removed ~/.config/systemd/user/$${f##*/}$(NC)"; \
		fi \
	done
	@dst="$(BIN_DIR)/backup"; \
	 if [ -L "$$dst" ]; then \
		rm "$$dst"; \
		printf '%b\n' "  $(GREEN)✓ Removed ~/.local/bin/backup$(NC)"; \
	 fi
	@printf '%b\n' "  $(GRAY)Snapshots and ~/.env.local untouched.$(NC)"

# Update cloned repositories
update:
	@printf '%b\n' "$(BLUE)Updating dependencies...$(NC)"
	@if [ -d "$(OH_MY_ZSH_DIR)" ]; then \
		echo "  Updating oh-my-zsh..."; \
		cd "$(OH_MY_ZSH_DIR)" && git pull --ff-only; \
	fi
	@if [ -d "$(P10K_DIR)" ]; then \
		echo "  Updating powerlevel10k..."; \
		cd "$(P10K_DIR)" && git pull --ff-only; \
	fi
	@if [ -d "$(ZSH_COMPLETIONS_DIR)" ]; then \
		echo "  Updating zsh-completions..."; \
		cd "$(ZSH_COMPLETIONS_DIR)" && git pull --ff-only; \
	fi
	@if [ -d "$(ZSH_SYNTAX_DIR)" ]; then \
		echo "  Updating zsh-syntax-highlighting..."; \
		cd "$(ZSH_SYNTAX_DIR)" && git pull --ff-only; \
	fi
	@$(MAKE) gitstatus
	@printf '%b\n' "$(GREEN)✓ Update complete$(NC)"

# Remove symlinks
clean:
	@printf '%b\n' "$(BLUE)Removing symlinks...$(NC)"
	@for entry in $(SYMLINKS); do \
		file="$${entry%%:*}"; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ Removed $$file$(NC)"; \
		fi \
	done
	@for entry in $(DIR_SYMLINKS); do \
		dir="$${entry%%:*}"; \
		dst="$(HOME_DIR)/$$dir"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ Removed $$dir$(NC)"; \
		fi \
	done
	@if [ -L "$(HOME_DIR)/dotfiles" ] && [ "$$(readlink $(HOME_DIR)/dotfiles)" = "$(DOTFILES)" ]; then \
		rm "$(HOME_DIR)/dotfiles"; \
		printf '%b\n' "  $(GREEN)✓ Removed ~/dotfiles$(NC)"; \
	fi
	@if [ -L "$(HOME_DIR)/.claude-code" ] && [ "$$(readlink $(HOME_DIR)/.claude-code)" = "$(DOTFILES)/claude-code" ]; then \
		rm "$(HOME_DIR)/.claude-code"; \
		printf '%b\n' "  $(GREEN)✓ Removed ~/.claude-code$(NC)"; \
	fi
	@if [ -L "$(HOME_DIR)/.claude/settings.json" ] && [ "$$(readlink $(HOME_DIR)/.claude/settings.json)" = "$(DOTFILES)/claude-settings.json" ]; then \
		rm "$(HOME_DIR)/.claude/settings.json"; \
		printf '%b\n' "  $(GREEN)✓ Removed ~/.claude/settings.json$(NC)"; \
	fi
	@for script in "$(DOTFILES)"/bin/*.sh; do \
		[ -e "$$script" ] || continue; \
		name="$${script##*/}"; \
		name="$${name%.sh}"; \
		case " $(OPTIN_SCRIPTS) " in *" $$name "*) continue;; esac; \
		dst="$(BIN_DIR)/$$name"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			printf '%b\n' "  $(GREEN)✓ Removed ~/.local/bin/$$name$(NC)"; \
		fi \
	done
	@printf '%b\n' "$(GREEN)✓ Clean complete$(NC)"

# Check installation status
check:
	@echo ""
	@printf '%b\n' "$(BLUE)=== Dotfiles Status ===$(NC)"
	@echo ""
	@printf '%b\n' "$(BLUE)Git Dependencies:$(NC)"
	@if [ -d "$(OH_MY_ZSH_DIR)" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) oh-my-zsh"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) oh-my-zsh (run: make deps)"; \
	fi
	@if [ -d "$(P10K_DIR)" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) powerlevel10k"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) powerlevel10k (run: make deps)"; \
	fi
	@if [ -d "$(ZSH_COMPLETIONS_DIR)" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) zsh-completions"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) zsh-completions (run: make deps)"; \
	fi
	@if [ -d "$(ZSH_SYNTAX_DIR)" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) zsh-syntax-highlighting"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) zsh-syntax-highlighting (run: make deps)"; \
	fi
	@echo ""
	@printf '%b\n' "$(BLUE)Symlinks:$(NC)"
	@for entry in $(SYMLINKS) $(DIR_SYMLINKS); do \
		file="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$file" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			printf '%b\n' "  $(GRAY)○$(NC) $(GRAY)$$file ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -L "$$dst" ]; then \
			printf '%b\n' "  $(GREEN)✓$(NC) $$file"; \
		elif [ -e "$$dst" ]; then \
			printf '%b\n' "  $(YELLOW)!$(NC) $$file (exists but not symlinked)"; \
		else \
			printf '%b\n' "  $(RED)✗$(NC) $$file (missing)"; \
		fi \
	done
	@echo ""
	@$(MAKE) check-fonts
	@echo ""
	@$(MAKE) check-wscons
	@echo ""
	@$(MAKE) check-gitstatus
	@echo ""
	@$(MAKE) check-tools

# Check for recommended tools
check-tools:
	@printf '%b\n' "$(BLUE)Recommended Tools:$(NC)"
	@# Required
	@if command -v git >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) git"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) git (REQUIRED)"; \
	fi
	@if command -v zsh >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) zsh"; \
	else \
		printf '%b\n' "  $(RED)✗$(NC) zsh (REQUIRED)"; \
	fi
	@# Optional but recommended
	@if command -v fzf >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) fzf"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) fzf (optional - fuzzy finder: https://github.com/junegunn/fzf)"; \
	fi
	@if command -v fd >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) fd"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) fd (optional - fast find: https://github.com/sharkdp/fd)"; \
	fi
	@if command -v rg >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) rg (ripgrep)"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) rg (optional - ripgrep: https://github.com/BurntSushi/ripgrep)"; \
	fi
	@if command -v lsd >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) lsd"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) lsd (optional - ls replacement: https://github.com/lsd-rs/lsd)"; \
	fi
	@if command -v grc >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) grc"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) grc (optional - colorizes docker/etc: https://github.com/garabik/grc)"; \
	fi
	@if command -v nvim >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) nvim"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) nvim (optional - neovim)"; \
	fi
	@if command -v ag >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) ag"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) ag (optional - the silver searcher: https://github.com/ggreer/the_silver_searcher)"; \
	fi
	@if command -v ghostty >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) ghostty"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) ghostty (optional - ghostty terminal: https://ghostty.org/)"; \
	fi
	@if command -v fortune >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) fortune"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) fortune (optional)"; \
	fi
	@if command -v emacs >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) emacs"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) emacs (optional)"; \
	fi
	@if command -v go >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) go"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) go (optional - https://go.dev/dl/)"; \
	fi
	@if command -v gopls >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) gopls"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) gopls (optional - Go LSP; run: make go-tools)"; \
	fi
	@if command -v clangd >/dev/null 2>&1 || [ -x /opt/homebrew/opt/llvm/bin/clangd ] || [ -x /usr/local/opt/llvm/bin/clangd ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) clangd"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) clangd (optional - C/C++ LSP; Linux: sudo zypper in clang, macOS: brew install llvm)"; \
	fi
	@if command -v clang-format >/dev/null 2>&1 || [ -x /opt/homebrew/opt/llvm/bin/clang-format ] || [ -x /usr/local/opt/llvm/bin/clang-format ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) clang-format"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) clang-format (optional - C/C++ formatter; ships with clang)"; \
	fi
	@if command -v g++ >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) g++"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) g++ (optional - C/C++ compiler; part of gcc)"; \
	fi
	@if command -v cmake >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) cmake"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) cmake (optional - C/C++ build system: https://cmake.org/download/)"; \
	fi
	@cargo_bin="$(HOME_DIR)/.cargo/bin"; \
	if command -v rustc >/dev/null 2>&1 || [ -x "$$cargo_bin/rustc" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) rustc"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) rustc (optional - Rust toolchain: https://rustup.rs/)"; \
	fi
	@cargo_bin="$(HOME_DIR)/.cargo/bin"; \
	if command -v cargo >/dev/null 2>&1 || [ -x "$$cargo_bin/cargo" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) cargo"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) cargo (optional - Rust build tool)"; \
	fi
	@cargo_bin="$(HOME_DIR)/.cargo/bin"; \
	if command -v rust-analyzer >/dev/null 2>&1 || [ -x "$$cargo_bin/rust-analyzer" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) rust-analyzer"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) rust-analyzer (optional - Rust LSP; rustup component add rust-analyzer)"; \
	fi
	@cargo_bin="$(HOME_DIR)/.cargo/bin"; \
	if command -v rustfmt >/dev/null 2>&1 || [ -x "$$cargo_bin/rustfmt" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) rustfmt"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) rustfmt (optional - Rust formatter; rustup component add rustfmt)"; \
	fi
	@if command -v lazygit >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) lazygit"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) lazygit (optional: https://github.com/jesseduffield/lazygit)"; \
	fi
	@if command -v diff-so-fancy >/dev/null 2>&1; then \
		printf '%b\n' "  $(GREEN)✓$(NC) diff-so-fancy"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) diff-so-fancy (optional - git diff: https://github.com/so-fancy/diff-so-fancy)"; \
	fi
	@lisp=""; \
	for impl in $(LISP_IMPLS); do \
		if command -v "$$impl" >/dev/null 2>&1; then \
			lisp="$$impl"; \
			break; \
		fi; \
	done; \
	if [ -n "$$lisp" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) $$lisp (Common Lisp)"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) Common Lisp implementation (optional - needed for quicklisp)"; \
	fi; \
	if [ -f "$(QUICKLISP_DIR)/setup.lisp" ]; then \
		printf '%b\n' "  $(GREEN)✓$(NC) quicklisp"; \
	else \
		printf '%b\n' "  $(YELLOW)○$(NC) quicklisp (optional - run: make quicklisp)"; \
	fi
	@# NetBSD-specific (ctwm session dependencies)
	@if [ "$$(uname -s)" = "NetBSD" ]; then \
		printf '%b\n' "  $(BLUE)NetBSD ctwm packages:$(NC)"; \
		missing=""; \
		for tool in ctwm autocutsel xclipboard xterm xrdb; do \
			if command -v "$$tool" >/dev/null 2>&1; then \
				printf '%b\n' "  $(GREEN)✓$(NC) $$tool"; \
			else \
				printf '%b\n' "  $(YELLOW)○$(NC) $$tool"; \
				missing="$$missing $$tool"; \
			fi; \
		done; \
		if [ -n "$$missing" ]; then \
			printf '%b\n' "  $(YELLOW)Install missing ctwm packages: pkgin install$$missing$(NC)"; \
		else \
			printf '%b\n' "  $(GREEN)✓$(NC) all ctwm packages installed"; \
		fi; \
	fi
	@# macOS-specific
	@if [ "$$(uname -s)" = "Darwin" ]; then \
		if command -v gsed >/dev/null 2>&1; then \
			printf '%b\n' "  $(GREEN)✓$(NC) gsed (GNU sed)"; \
		else \
			printf '%b\n' "  $(YELLOW)○$(NC) gsed (optional - GNU sed for macOS)"; \
		fi; \
		if command -v trash >/dev/null 2>&1; then \
			printf '%b\n' "  $(GREEN)✓$(NC) trash"; \
		else \
			printf '%b\n' "  $(YELLOW)○$(NC) trash (optional - safe rm)"; \
		fi; \
	fi
	@echo ""
