;;; early-init.el --- Settings that must precede package loading  -*- lexical-binding: t -*-

;;; Code:

;; straight.el manages packages.
(setq package-enable-at-startup nil)

;; lsp-mode reads this when it is byte-compiled and again when it loads. The two
;; must agree, so set it before straight can build anything.
(setenv "LSP_USE_PLISTS" "true")

;; Hold off GC until init finishes; init.el restores a working threshold.
(setq gc-cons-threshold most-positive-fixnum)

;; Set through the frame alist so the daemon never builds the bars it would hide.
(setq default-frame-alist '((font . "Hack-12")
                            (tool-bar-lines . 0)
                            (vertical-scroll-bars . nil)
                            (horizontal-scroll-bars . nil)))

(provide 'early-init)
;;; early-init.el ends here
