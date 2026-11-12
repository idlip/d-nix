;;; early-init.el --- Emacs 27+ pre-initialisation config -*- lexical-binding: t; -*-

;;; Commentary:

;; Emacs 27+ loads this file before (normally) calling
;; `package-initialize'.  We use this file to suppress that automatic
;; behaviour so that startup is consistent across Emacs versions.

;; Tangled File, no need to edit !!!

;;; Code:

(setq default-frame-alist
      '((fullscreen . maximized)
        (vertical-scroll-bars . nil)
        (horizontal-scroll-bars . nil)
        ;; Setting the face in here prevents flashes of
        ;; color as the theme gets activated
        (background-color . "#000000")
        (foreground-color . "#ffffff")
        (ns-appearance . dark)
        (ns-transparent-titlebar . t)))

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(set-fringe-mode 10)

(setq gnutls-verify-error t)
(setq tls-checktrust t)
(setq gnutls-min-prime-bits 3072)

(defconst d/on-droid (eq system-type 'android))
(defconst d/on-foss (string= (system-name) "foss"))
(defconst d/on-gdk (string= (system-name) "gdk"))

;; Emacs (gui app) is also amazing in android
;; https://sourceforge.net/projects/android-ports-for-gnu-emacs/files/termux/
(when d/on-droid
  (setenv "PATH" (format "%s:%s" "/data/data/com.termux/files/usr/bin"
		                 (getenv "PATH")))
  (setenv "LD_LIBRARY_PATH" (format "%s:%s"
				                    "/data/data/com.termux/files/usr/lib"
				                    (getenv "LD_LIBRARY_PATH")))
  (push "/data/data/com.termux/files/usr/bin" exec-path))

(setf use-default-font-for-symbols nil)
(set-face-attribute
 'default nil
 :family (if d/on-droid "Code D OnePiece" "Code D OnePiece")
 :height (if d/on-droid 170 130))
(set-face-attribute
 'variable-pitch nil
 :family (if d/on-droid "Code D Haki" "Code D Haki")
 :height 1.1)
(set-face-attribute 'fixed-pitch nil :family (if d/on-droid "Code D OnePiece" "Code D OnePiece"))

(set-fontset-font t nil (font-spec :family "Symbols Nerd Font Mono") nil 'prepend)
(set-fontset-font t nil (font-spec :family "Noto Color Emoji") nil 'prepend)
(set-fontset-font "fontset-default" nil "Symbols Nerd Font Mono" nil 'prepend)

(global-font-lock-mode 1)

(provide 'early-init)
;;; early-init.el ends here
