;;; early-init.el — runs before the GUI frame is created  -*- lexical-binding: t; -*-
;;
;; This file is loaded before init.el, before any frame is painted.
;; Its purpose is to suppress visual noise (tool bar, scroll bars) so
;; that the user never sees them flash on screen.
;;
;; macOS re-enables the menu bar later in config/macos.el because the
;; macOS convention is to keep the native menu bar visible.

;; Silence "Missing `lexical-binding' cookie" warnings for third-party
;; files we don't control: the distro's site-start.d/vterm-init.el and
;; Quicklisp's slime-helper.el / SLIME contribs.  Every file in this repo
;; carries the cookie.  site-start runs before this file, but Emacs 31
;; delays those early warnings until after init, so suppressing the type
;; here still silences the replay.
(add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie) nil #'equal)

;; Disable UI chrome that flashes before init.el configures it.
;; Re-enable per-platform in config/macos.el or personal preferences.
;;(push '(menu-bar-lines . 0) default-frame-alist)
;;(push '(tool-bar-lines . 0) default-frame-alist)
;;(push '(vertical-scroll-bars) default-frame-alist)
;;(push '(horizontal-scroll-bars) default-frame-alist)

;; Resize frames by pixels rather than columns/lines — avoids
;; flickering as Emacs sizes itself to fit the window.
(setq frame-resize-pixelwise t)

;; Don't natively compile loaded .elc files in the background.  Emacs 31
;; defaults to `native-comp-jit-compilation' being enabled, so on a cold
;; `eln-cache' every package loaded by init.el spawns an
;; `emacs --batch' compiler child at ~100% CPU, one after another.  This
;; lasts tens of seconds on a fast machine and minutes on slower ones
;; (and restarts from scratch if Emacs exits early).  Existing .eln
;; files are still loaded; packages without one simply run bytecode.
;; Set these in early-init so they take effect before init.el loads any
;; packages.  (The distro's `site-start.el' can still trigger one
;; compile of `cl-seq' on a completely empty cache before this file
;; runs.)
(when (boundp 'inhibit-automatic-native-compilation)
  (setq inhibit-automatic-native-compilation t))
(when (boundp 'native-comp-jit-compilation)
  (setq native-comp-jit-compilation nil))
(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

;;; early-init.el ends here
