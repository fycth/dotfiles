;;; early-init.el — runs before the GUI frame is created  -*- lexical-binding: t; -*-
;;
;; This file is loaded before init.el, before any frame is painted.
;; Its purpose is to suppress visual noise (tool bar, scroll bars) so
;; that the user never sees them flash on screen.
;;
;; macOS re-enables the menu bar later in config/macos.el because the
;; macOS convention is to keep the native menu bar visible.

;; Disable UI chrome that flashes before init.el configures it.
;; Re-enable per-platform in config/macos.el or personal preferences.
;;(push '(menu-bar-lines . 0) default-frame-alist)
;;(push '(tool-bar-lines . 0) default-frame-alist)
;;(push '(vertical-scroll-bars) default-frame-alist)
;;(push '(horizontal-scroll-bars) default-frame-alist)

;; Resize frames by pixels rather than columns/lines — avoids
;; flickering as Emacs sizes itself to fit the window.
(setq frame-resize-pixelwise t)

;;; early-init.el ends here
