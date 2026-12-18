# Dotfiles Makefile - Cross-platform (macOS/Linux)
# Re-entrant: safe to run multiple times

SHELL := /bin/bash
DOTFILES := $(shell pwd)
HOME_DIR := $(HOME)
BIN_DIR := $(HOME_DIR)/.local/bin
OS := $(shell uname -s)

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
	ctwm-session:ctwm

# Maple Mono font - used by the Emacs config (family "Maple Mono") and the
# Ghostty config (family "Maple Mono NF"). Both static TTF builds are pulled
# from the GitHub release zips below.
MAPLE_REPO := subframe7536/maple-font
ifeq ($(OS),Darwin)
FONT_DIR := $(HOME_DIR)/Library/Fonts
else
FONT_DIR := $(HOME_DIR)/.local/share/fonts
endif

.PHONY: all install check clean update help deps symlinks bin-scripts go-tools emacs-grammars emacs-grammars-force test-emacs fonts check-fonts claude setup-backup clean-backup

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
	@echo "  make fonts    - Install the Maple Mono font if it's missing"
	@echo "  make claude   - Link Claude Code config if claude is installed"
	@echo "  make update   - Update git-cloned dependencies"
	@echo "  make clean    - Remove symlinks (keeps cloned repos)"
	@echo ""
	@echo "  make setup-backup - Install the restic backup system (opt-in, NOT part of install)"
	@echo "  make clean-backup - Remove the backup system's links"
	@echo ""

install: deps symlinks bin-scripts go-tools emacs-grammars fonts claude
	@echo ""
	@echo -e "$(GREEN)✓ Installation complete!$(NC)"
	@echo ""
	@$(MAKE) --no-print-directory check-tools

# Clone git dependencies
deps: $(OH_MY_ZSH_DIR) $(P10K_DIR) $(ZSH_COMPLETIONS_DIR) $(ZSH_SYNTAX_DIR)

$(OH_MY_ZSH_DIR):
	@echo -e "$(BLUE)Cloning oh-my-zsh...$(NC)"
	@git clone --depth=1 $(OH_MY_ZSH_REPO) $@

$(P10K_DIR):
	@echo -e "$(BLUE)Cloning powerlevel10k...$(NC)"
	@mkdir -p $(dir $@)
	@git clone --depth=1 $(P10K_REPO) $@

$(ZSH_COMPLETIONS_DIR):
	@echo -e "$(BLUE)Cloning zsh-completions...$(NC)"
	@mkdir -p $(dir $@)
	@git clone --depth=1 $(ZSH_COMPLETIONS_REPO) $@

$(ZSH_SYNTAX_DIR):
	@echo -e "$(BLUE)Cloning zsh-syntax-highlighting...$(NC)"
	@mkdir -p $(dir $@)
	@git clone --depth=1 $(ZSH_SYNTAX_REPO) $@

# Create symlinks
symlinks:
	@echo -e "$(BLUE)Creating symlinks...$(NC)"
	@# Regular file symlinks
	@for entry in $(SYMLINKS); do \
		file="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$file" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			echo -e "  $(GRAY)○ $$file ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		src="$(DOTFILES)/$$file"; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -e "$$src" ]; then \
			if [ -L "$$dst" ]; then \
				echo -e "  $(YELLOW)↷ $$file (already linked)$(NC)"; \
			elif [ -e "$$dst" ]; then \
				echo -e "  $(RED)✗ $$file (exists, skipping - backup manually)$(NC)"; \
			else \
				ln -s "$$src" "$$dst"; \
				echo -e "  $(GREEN)✓ $$file$(NC)"; \
			fi \
		fi \
	done
	@# Directory symlinks
	@for entry in $(DIR_SYMLINKS); do \
		dir="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$dir" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			echo -e "  $(GRAY)○ $$dir ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		src="$(DOTFILES)/$$dir"; \
		dst="$(HOME_DIR)/$$dir"; \
		parent_dir=$$(dirname "$$dst"); \
		if [ -e "$$src" ]; then \
			mkdir -p "$$parent_dir"; \
			if [ -L "$$dst" ]; then \
				echo -e "  $(YELLOW)↷ $$dir (already linked)$(NC)"; \
			elif [ -e "$$dst" ]; then \
				echo -e "  $(RED)✗ $$dir (exists, skipping - backup manually)$(NC)"; \
			else \
				ln -s "$$src" "$$dst"; \
				echo -e "  $(GREEN)✓ $$dir$(NC)"; \
			fi \
		fi \
	done
	@# Dotfiles directory symlink (for ZSH_CUSTOM)
	@if [ "$(DOTFILES)" != "$(HOME_DIR)/dotfiles" ]; then \
		if [ -L "$(HOME_DIR)/dotfiles" ]; then \
			echo -e "  $(YELLOW)↷ ~/dotfiles (already linked)$(NC)"; \
		elif [ -e "$(HOME_DIR)/dotfiles" ]; then \
			echo -e "  $(RED)✗ ~/dotfiles (exists, skipping)$(NC)"; \
		else \
			ln -s "$(DOTFILES)" "$(HOME_DIR)/dotfiles"; \
			echo -e "  $(GREEN)✓ ~/dotfiles -> $(DOTFILES)$(NC)"; \
		fi \
	fi

# Link custom scripts: bin/<name>.sh -> ~/.local/bin/<name> (suffix dropped).
# The source gets +x since symlink executability comes from the target.
bin-scripts:
	@echo -e "$(BLUE)Custom scripts...$(NC)"
	@mkdir -p "$(BIN_DIR)"
	@for script in "$(DOTFILES)"/bin/*.sh; do \
		[ -e "$$script" ] || continue; \
		name="$${script##*/}"; \
		name="$${name%.sh}"; \
		case " $(OPTIN_SCRIPTS) " in *" $$name "*) \
			echo -e "  $(GRAY)○ $$name (opt-in - run: make setup-backup)$(NC)"; \
			continue;; \
		esac; \
		dep=""; \
		for entry in $(SCRIPT_DEPS); do \
			case "$${entry%%:*}" in "$$name") dep="$${entry#*:}";; esac; \
		done; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			echo -e "  $(GRAY)○ $$name ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		dst="$(BIN_DIR)/$$name"; \
		chmod +x "$$script"; \
		if [ -L "$$dst" ]; then \
			echo -e "  $(YELLOW)↷ $$name (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			echo -e "  $(RED)✗ $$name (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$script" "$$dst"; \
			echo -e "  $(GREEN)✓ $$name$(NC)"; \
		fi \
	done

# Install Go tools (gopls, etc.) via `go install` - skipped if Go is absent
go-tools:
	@echo -e "$(BLUE)Go tools...$(NC)"
	@if ! command -v go >/dev/null 2>&1; then \
		echo -e "  $(GRAY)○ Go not installed - skipping (see https://go.dev/dl/)$(NC)"; \
	else \
		gobin="$$(go env GOBIN)"; \
		[ -z "$$gobin" ] && gobin="$$(go env GOPATH)/bin"; \
		for entry in $(GO_TOOLS); do \
			tool="$${entry%%:*}"; \
			pkg="$${entry#*:}"; \
			if command -v "$$tool" >/dev/null 2>&1 || [ -x "$$gobin/$$tool" ]; then \
				echo -e "  $(YELLOW)↷ $$tool (already installed)$(NC)"; \
			else \
				echo -e "  $(BLUE)Installing $$tool...$(NC)"; \
				if go install "$$pkg"; then \
					echo -e "  $(GREEN)✓ $$tool$(NC)"; \
				else \
					echo -e "  $(RED)✗ $$tool (install failed)$(NC)"; \
				fi; \
			fi; \
		done; \
	fi

# Install Emacs tree-sitter grammars - skipped if Emacs is absent.
# Delegates to `my/treesit-install-missing' in .emacs.d/config/treesitter.el,
# the same function Emacs runs to self-heal on startup.
#   emacs-grammars       - build only grammars that are missing
#   emacs-grammars-force - rebuild all (use after changing a pinned revision)
emacs-grammars:       TS_ARGS := t
emacs-grammars-force: TS_ARGS := t t
emacs-grammars emacs-grammars-force:
	@echo -e "$(BLUE)Emacs tree-sitter grammars...$(NC)"
	@if ! command -v emacs >/dev/null 2>&1; then \
		echo -e "  $(GRAY)○ Emacs not installed - skipping$(NC)"; \
	elif ! command -v git >/dev/null 2>&1; then \
		echo -e "  $(YELLOW)○ git required to build grammars - skipping$(NC)"; \
	else \
		emacs --batch \
		      -l "$(DOTFILES)/.emacs.d/config/treesitter.el" \
		      --eval '(my/treesit-install-missing $(TS_ARGS))' 2>&1 \
		  | sed 's/^/  /'; \
	fi

# Run the Emacs Lisp test suite (ERT) - skipped if Emacs is absent.
test-emacs:
	@echo -e "$(BLUE)Emacs tests...$(NC)"
	@if ! command -v emacs >/dev/null 2>&1; then \
		echo -e "  $(GRAY)○ Emacs not installed - skipping$(NC)"; \
	else \
		set -o pipefail; \
		emacs -Q --batch \
		      -l "$(DOTFILES)/.emacs.d/tests/markdown-move-test.el" \
		      -l "$(DOTFILES)/.emacs.d/tests/cpp-test.el" \
		      -f ert-run-tests-batch-and-exit 2>&1 \
		  | sed 's/^/  /'; \
	fi

# Install the Maple Mono font from GitHub releases - skipped per-variant if it
# is already installed, or entirely if curl/unzip are missing. Re-entrant.
# Installs two families: "Maple Mono" (used by Emacs) and "Maple Mono NF" (used
# by Ghostty). TTFs land in $(FONT_DIR) - ~/Library/Fonts on macOS,
# ~/.local/share/fonts on Linux.
fonts:
	@echo -e "$(BLUE)Fonts...$(NC)"
	@font_dir="$(FONT_DIR)"; mkdir -p "$$font_dir"; \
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
			echo -e "  $(YELLOW)↷ $$name (already installed)$(NC)"; \
			return 0; \
		fi; \
		if ! command -v curl >/dev/null 2>&1 || ! command -v unzip >/dev/null 2>&1; then \
			echo -e "  $(GRAY)○ $$name (needs curl + unzip - skipping)$(NC)"; \
			return 0; \
		fi; \
		echo -e "  $(BLUE)Installing $$name...$(NC)"; \
		tmp="$$(mktemp -d "$${TMPDIR:-/tmp}/maple.XXXXXX")"; \
		url="https://github.com/$(MAPLE_REPO)/releases/latest/download/$$asset"; \
		if curl -fsSL "$$url" -o "$$tmp/font.zip" && unzip -qo "$$tmp/font.zip" -d "$$tmp/ttf"; then \
			find "$$tmp/ttf" -name '*.ttf' -exec cp {} "$$font_dir/" \; ; \
			echo -e "  $(GREEN)✓ $$name$(NC)"; \
		else \
			echo -e "  $(RED)✗ $$name (download failed: $$url)$(NC)"; \
		fi; \
		rm -rf "$$tmp"; \
	}; \
	install_font "Maple Mono" "MapleMono-TTF.zip"; \
	install_font "Maple Mono NF" "MapleMono-NF.zip"; \
	if [ "$(OS)" != "Darwin" ] && command -v fc-cache >/dev/null 2>&1; then \
		fc-cache -f "$$font_dir" >/dev/null 2>&1; \
		echo -e "  $(GRAY)font cache refreshed$(NC)"; \
	fi

# Report Maple Mono font status without installing anything (used by `check`).
check-fonts:
	@echo -e "$(BLUE)Fonts:$(NC)"
	@font_dir="$(FONT_DIR)"; \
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
			echo -e "  $(GREEN)✓$(NC) $$name"; \
		else \
			echo -e "  $(YELLOW)○$(NC) $$name (run: make fonts)"; \
		fi; \
	done

# Symlink Claude Code config - skipped entirely if claude is not installed.
# Links claude-code/ -> ~/.claude-code and claude-settings.json ->
# ~/.claude/settings.json (the settings symlink is force-refreshed to keep
# this repo as the source of truth).
claude:
	@echo -e "$(BLUE)Claude Code config...$(NC)"
	@if ! command -v claude >/dev/null 2>&1; then \
		echo -e "  $(GRAY)○ claude not installed - skipping$(NC)"; \
	else \
		src_dir="$(DOTFILES)/claude-code"; \
		dst_dir="$(HOME_DIR)/.claude-code"; \
		if [ -L "$$dst_dir" ] && [ "$$(readlink "$$dst_dir")" = "$$src_dir" ]; then \
			echo -e "  $(YELLOW)↷ ~/.claude-code (already linked)$(NC)"; \
		elif [ -e "$$dst_dir" ] && [ ! -L "$$dst_dir" ]; then \
			echo -e "  $(RED)✗ ~/.claude-code (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -sfn "$$src_dir" "$$dst_dir"; \
			echo -e "  $(GREEN)✓ ~/.claude-code$(NC)"; \
		fi; \
		src_file="$(DOTFILES)/claude-settings.json"; \
		dst_file="$(HOME_DIR)/.claude/settings.json"; \
		mkdir -p "$(HOME_DIR)/.claude"; \
		if [ -L "$$dst_file" ] && [ "$$(readlink "$$dst_file")" = "$$src_file" ]; then \
			echo -e "  $(YELLOW)↷ ~/.claude/settings.json (already linked)$(NC)"; \
		else \
			ln -sf "$$src_file" "$$dst_file"; \
			echo -e "  $(GREEN)✓ ~/.claude/settings.json$(NC)"; \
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
	@echo -e "$(BLUE)Backup setup...$(NC)"
	@mkdir -p "$(BACKUP_ETC_DIR)" "$(BACKUP_UNIT_DIR)" "$(BIN_DIR)"
	@# Policy files -> ~/.local/etc. The repo is the source of truth; these
	@# are symlinks, so editing either side edits both.
	@for f in "$(DOTFILES)"/cfg/backup.conf "$(DOTFILES)"/cfg/backup-include.txt "$(DOTFILES)"/cfg/backup-exclude.txt; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_ETC_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			echo -e "  $(YELLOW)↷ ~/.local/etc/$${f##*/} (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			echo -e "  $(RED)✗ ~/.local/etc/$${f##*/} (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$f" "$$dst"; \
			echo -e "  $(GREEN)✓ ~/.local/etc/$${f##*/}$(NC)"; \
		fi \
	done
	@# systemd user units -> ~/.config/systemd/user
	@for f in "$(DOTFILES)"/cfg/systemd/*.service "$(DOTFILES)"/cfg/systemd/*.timer; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_UNIT_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			echo -e "  $(YELLOW)↷ ~/.config/systemd/user/$${f##*/} (already linked)$(NC)"; \
		elif [ -e "$$dst" ]; then \
			echo -e "  $(RED)✗ ~/.config/systemd/user/$${f##*/} (exists, skipping - backup manually)$(NC)"; \
		else \
			ln -s "$$f" "$$dst"; \
			echo -e "  $(GREEN)✓ ~/.config/systemd/user/$${f##*/}$(NC)"; \
		fi \
	done
	@# The script itself, linked here rather than by bin-scripts so it only
	@# lands on a machine that asked for it.
	@chmod +x "$(DOTFILES)/bin/backup.sh"
	@dst="$(BIN_DIR)/backup"; \
	 if [ -L "$$dst" ]; then \
		echo -e "  $(YELLOW)↷ ~/.local/bin/backup (already linked)$(NC)"; \
	 elif [ -e "$$dst" ]; then \
		echo -e "  $(RED)✗ ~/.local/bin/backup (exists, skipping - backup manually)$(NC)"; \
	 else \
		ln -s "$(DOTFILES)/bin/backup.sh" "$$dst"; \
		echo -e "  $(GREEN)✓ ~/.local/bin/backup$(NC)"; \
	 fi
	@echo ""
	@echo -e "$(BLUE)Next steps:$(NC)"
	@echo -e "  $(GRAY)1. Put BACKUP_REPO, BACKUP_HOST, RESTIC_PASSWORD, AWS_ACCESS_KEY_ID,$(NC)"
	@echo -e "  $(GRAY)   AWS_SECRET_ACCESS_KEY and AWS_DEFAULT_REGION in ~/.env.local,$(NC)"
	@echo -e "  $(GRAY)   then: chmod 600 ~/.env.local$(NC)"
	@echo -e "  $(GRAY)2. backup init                            # create the repository, once ever$(NC)"
	@echo -e "  $(GRAY)3. backup                                 # first run - takes hours, watch it$(NC)"
	@echo -e "  $(GRAY)4. systemctl --user daemon-reload$(NC)"
	@echo -e "  $(GRAY)5. systemctl --user enable --now backup.timer backup-maintain.timer$(NC)"
	@echo -e "  $(GRAY)6. Read cfg/backup-restore.md BEFORE you need it.$(NC)"

# Inverse of setup-backup. Note that removing the unit symlinks does not stop
# an already-enabled timer -- systemd keeps trying to start a unit whose file
# has disappeared. Disable it first.
clean-backup:
	@echo -e "$(BLUE)Removing backup links...$(NC)"
	@echo -e "  $(YELLOW)If the timers are enabled, stop them first:$(NC)"
	@echo -e "  $(GRAY)  systemctl --user disable --now backup.timer backup-maintain.timer$(NC)"
	@for f in "$(DOTFILES)"/cfg/backup.conf "$(DOTFILES)"/cfg/backup-include.txt "$(DOTFILES)"/cfg/backup-exclude.txt; do \
		dst="$(BACKUP_ETC_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			echo -e "  $(GREEN)✓ Removed ~/.local/etc/$${f##*/}$(NC)"; \
		fi \
	done
	@for f in "$(DOTFILES)"/cfg/systemd/*.service "$(DOTFILES)"/cfg/systemd/*.timer; do \
		[ -e "$$f" ] || continue; \
		dst="$(BACKUP_UNIT_DIR)/$${f##*/}"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			echo -e "  $(GREEN)✓ Removed ~/.config/systemd/user/$${f##*/}$(NC)"; \
		fi \
	done
	@dst="$(BIN_DIR)/backup"; \
	 if [ -L "$$dst" ]; then \
		rm "$$dst"; \
		echo -e "  $(GREEN)✓ Removed ~/.local/bin/backup$(NC)"; \
	 fi
	@echo -e "  $(GRAY)Snapshots and ~/.env.local untouched.$(NC)"

# Update cloned repositories
update:
	@echo -e "$(BLUE)Updating dependencies...$(NC)"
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
	@echo -e "$(GREEN)✓ Update complete$(NC)"

# Remove symlinks
clean:
	@echo -e "$(BLUE)Removing symlinks...$(NC)"
	@for entry in $(SYMLINKS); do \
		file="$${entry%%:*}"; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			echo -e "  $(GREEN)✓ Removed $$file$(NC)"; \
		fi \
	done
	@for entry in $(DIR_SYMLINKS); do \
		dir="$${entry%%:*}"; \
		dst="$(HOME_DIR)/$$dir"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			echo -e "  $(GREEN)✓ Removed $$dir$(NC)"; \
		fi \
	done
	@if [ -L "$(HOME_DIR)/dotfiles" ] && [ "$$(readlink $(HOME_DIR)/dotfiles)" = "$(DOTFILES)" ]; then \
		rm "$(HOME_DIR)/dotfiles"; \
		echo -e "  $(GREEN)✓ Removed ~/dotfiles$(NC)"; \
	fi
	@if [ -L "$(HOME_DIR)/.claude-code" ] && [ "$$(readlink $(HOME_DIR)/.claude-code)" = "$(DOTFILES)/claude-code" ]; then \
		rm "$(HOME_DIR)/.claude-code"; \
		echo -e "  $(GREEN)✓ Removed ~/.claude-code$(NC)"; \
	fi
	@if [ -L "$(HOME_DIR)/.claude/settings.json" ] && [ "$$(readlink $(HOME_DIR)/.claude/settings.json)" = "$(DOTFILES)/claude-settings.json" ]; then \
		rm "$(HOME_DIR)/.claude/settings.json"; \
		echo -e "  $(GREEN)✓ Removed ~/.claude/settings.json$(NC)"; \
	fi
	@for script in "$(DOTFILES)"/bin/*.sh; do \
		[ -e "$$script" ] || continue; \
		name="$${script##*/}"; \
		name="$${name%.sh}"; \
		case " $(OPTIN_SCRIPTS) " in *" $$name "*) continue;; esac; \
		dst="$(BIN_DIR)/$$name"; \
		if [ -L "$$dst" ]; then \
			rm "$$dst"; \
			echo -e "  $(GREEN)✓ Removed ~/.local/bin/$$name$(NC)"; \
		fi \
	done
	@echo -e "$(GREEN)✓ Clean complete$(NC)"

# Check installation status
check:
	@echo ""
	@echo -e "$(BLUE)=== Dotfiles Status ===$(NC)"
	@echo ""
	@echo -e "$(BLUE)Git Dependencies:$(NC)"
	@if [ -d "$(OH_MY_ZSH_DIR)" ]; then \
		echo -e "  $(GREEN)✓$(NC) oh-my-zsh"; \
	else \
		echo -e "  $(RED)✗$(NC) oh-my-zsh (run: make deps)"; \
	fi
	@if [ -d "$(P10K_DIR)" ]; then \
		echo -e "  $(GREEN)✓$(NC) powerlevel10k"; \
	else \
		echo -e "  $(RED)✗$(NC) powerlevel10k (run: make deps)"; \
	fi
	@if [ -d "$(ZSH_COMPLETIONS_DIR)" ]; then \
		echo -e "  $(GREEN)✓$(NC) zsh-completions"; \
	else \
		echo -e "  $(RED)✗$(NC) zsh-completions (run: make deps)"; \
	fi
	@if [ -d "$(ZSH_SYNTAX_DIR)" ]; then \
		echo -e "  $(GREEN)✓$(NC) zsh-syntax-highlighting"; \
	else \
		echo -e "  $(RED)✗$(NC) zsh-syntax-highlighting (run: make deps)"; \
	fi
	@echo ""
	@echo -e "$(BLUE)Symlinks:$(NC)"
	@for entry in $(SYMLINKS) $(DIR_SYMLINKS); do \
		file="$${entry%%:*}"; \
		dep="$${entry#*:}"; \
		if [ "$$file" = "$$dep" ]; then dep=""; fi; \
		if [ -n "$$dep" ] && ! command -v "$$dep" >/dev/null 2>&1; then \
			echo -e "  $(GRAY)○$(NC) $(GRAY)$$file ($$dep not installed)$(NC)"; \
			continue; \
		fi; \
		dst="$(HOME_DIR)/$$file"; \
		if [ -L "$$dst" ]; then \
			echo -e "  $(GREEN)✓$(NC) $$file"; \
		elif [ -e "$$dst" ]; then \
			echo -e "  $(YELLOW)!$(NC) $$file (exists but not symlinked)"; \
		else \
			echo -e "  $(RED)✗$(NC) $$file (missing)"; \
		fi \
	done
	@echo ""
	@$(MAKE) --no-print-directory check-fonts
	@echo ""
	@$(MAKE) --no-print-directory check-tools

# Check for recommended tools
check-tools:
	@echo -e "$(BLUE)Recommended Tools:$(NC)"
	@# Required
	@if command -v git >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) git"; \
	else \
		echo -e "  $(RED)✗$(NC) git (REQUIRED)"; \
	fi
	@if command -v zsh >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) zsh"; \
	else \
		echo -e "  $(RED)✗$(NC) zsh (REQUIRED)"; \
	fi
	@# Optional but recommended
	@if command -v fzf >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) fzf"; \
	else \
		echo -e "  $(YELLOW)○$(NC) fzf (optional - fuzzy finder: https://github.com/junegunn/fzf)"; \
	fi
	@if command -v fd >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) fd"; \
	else \
		echo -e "  $(YELLOW)○$(NC) fd (optional - fast find: https://github.com/sharkdp/fd)"; \
	fi
	@if command -v rg >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) rg (ripgrep)"; \
	else \
		echo -e "  $(YELLOW)○$(NC) rg (optional - ripgrep: https://github.com/BurntSushi/ripgrep)"; \
	fi
	@if command -v lsd >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) lsd"; \
	else \
		echo -e "  $(YELLOW)○$(NC) lsd (optional - ls replacement: https://github.com/lsd-rs/lsd)"; \
	fi
	@if command -v grc >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) grc"; \
	else \
		echo -e "  $(YELLOW)○$(NC) grc (optional - colorizes docker/etc: https://github.com/garabik/grc)"; \
	fi
	@if command -v nvim >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) nvim"; \
	else \
		echo -e "  $(YELLOW)○$(NC) nvim (optional - neovim)"; \
	fi
	@if command -v ag >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) ag"; \
	else \
		echo -e "  $(YELLOW)○$(NC) ag (optional - the silver searcher: https://github.com/ggreer/the_silver_searcher)"; \
	fi
	@if command -v ghostty >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) ghostty"; \
	else \
		echo -e "  $(YELLOW)○$(NC) ghostty (optional - ghostty terminal: https://ghostty.org/)"; \
	fi
	@if command -v fortune >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) fortune"; \
	else \
		echo -e "  $(YELLOW)○$(NC) fortune (optional)"; \
	fi
	@if command -v emacs >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) emacs"; \
	else \
		echo -e "  $(YELLOW)○$(NC) emacs (optional)"; \
	fi
	@if command -v go >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) go"; \
	else \
		echo -e "  $(YELLOW)○$(NC) go (optional - https://go.dev/dl/)"; \
	fi
	@if command -v gopls >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) gopls"; \
	else \
		echo -e "  $(YELLOW)○$(NC) gopls (optional - Go LSP; run: make go-tools)"; \
	fi
	@if command -v clangd >/dev/null 2>&1 || [ -x /opt/homebrew/opt/llvm/bin/clangd ] || [ -x /usr/local/opt/llvm/bin/clangd ]; then \
		echo -e "  $(GREEN)✓$(NC) clangd"; \
	else \
		echo -e "  $(YELLOW)○$(NC) clangd (optional - C/C++ LSP; Linux: sudo zypper in clang, macOS: brew install llvm)"; \
	fi
	@if command -v clang-format >/dev/null 2>&1 || [ -x /opt/homebrew/opt/llvm/bin/clang-format ] || [ -x /usr/local/opt/llvm/bin/clang-format ]; then \
		echo -e "  $(GREEN)✓$(NC) clang-format"; \
	else \
		echo -e "  $(YELLOW)○$(NC) clang-format (optional - C/C++ formatter; ships with clang)"; \
	fi
	@if command -v g++ >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) g++"; \
	else \
		echo -e "  $(YELLOW)○$(NC) g++ (optional - C/C++ compiler; part of gcc)"; \
	fi
	@if command -v cmake >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) cmake"; \
	else \
		echo -e "  $(YELLOW)○$(NC) cmake (optional - C/C++ build system: https://cmake.org/download/)"; \
	fi
	@if command -v lazygit >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) lazygit"; \
	else \
		echo -e "  $(YELLOW)○$(NC) lazygit (optional: https://github.com/jesseduffield/lazygit)"; \
	fi
	@if command -v diff-so-fancy >/dev/null 2>&1; then \
		echo -e "  $(GREEN)✓$(NC) diff-so-fancy"; \
	else \
		echo -e "  $(YELLOW)○$(NC) diff-so-fancy (optional - git diff: https://github.com/so-fancy/diff-so-fancy)"; \
	fi
	@if [ -f $(HOME_DIR)/quicklisp/slime-helper.el ]; then \
		echo -e "  $(GREEN)✓$(NC) quicklisp"; \
	else \
		echo -e "  $(YELLOW)○$(NC) quicklisp (optional)"; \
	fi
	@# NetBSD-specific (ctwm session dependencies)
	@if [ "$(OS)" = "NetBSD" ]; then \
		echo -e "  $(BLUE)NetBSD ctwm packages:$(NC)"; \
		missing=""; \
		for tool in ctwm autocutsel xclipboard xterm xrdb; do \
			if command -v "$$tool" >/dev/null 2>&1; then \
				echo -e "  $(GREEN)✓$(NC) $$tool"; \
			else \
				echo -e "  $(YELLOW)○$(NC) $$tool"; \
				missing="$$missing $$tool"; \
			fi; \
		done; \
		if [ -n "$$missing" ]; then \
			echo -e "  $(YELLOW)Install missing ctwm packages: pkgin install$$missing$(NC)"; \
		else \
			echo -e "  $(GREEN)✓$(NC) all ctwm packages installed"; \
		fi; \
	fi
	@# macOS-specific
	@if [ "$(OS)" = "Darwin" ]; then \
		if command -v gsed >/dev/null 2>&1; then \
			echo -e "  $(GREEN)✓$(NC) gsed (GNU sed)"; \
		else \
			echo -e "  $(YELLOW)○$(NC) gsed (optional - GNU sed for macOS)"; \
		fi; \
		if command -v trash >/dev/null 2>&1; then \
			echo -e "  $(GREEN)✓$(NC) trash"; \
		else \
			echo -e "  $(YELLOW)○$(NC) trash (optional - safe rm)"; \
		fi; \
	fi
	@echo ""
