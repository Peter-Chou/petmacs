;; init-check.el --- Font configurations.	-*- lexical-binding: t -*-

;;; Commentary:
;;
;; Font configurations.
;;

;;; Code:

(eval-when-compile
  (require 'init-const)
  (require 'init-custom)
  (require 'init-funcs))

(setq-default line-spacing 0.2) ; add 0.2 height between lines

(defun petmacs-setup-fonts ()
  "Setup fonts."
  ;; set default font
  (if (font-installed-p petmacs-font)
      (if (petmacs/ultra-screen-p)
          (set-face-attribute 'default nil :font (font-spec :name petmacs-font :size petmacs-ultra-screen-font-size))
        (set-face-attribute 'default nil :font (font-spec :name petmacs-font :size petmacs-font-size)))
    (message  (format "%s font is not installed, please install it for better ui display." petmacs-font)))

  ;; set chinese font
  (if (display-graphic-p)
      (dolist (charset '(kana han cjk-misc bopomofo))
        (set-fontset-font (frame-parameter nil 'font) charset
			              (font-spec :family petmacs-chinese-font))))

  ;; Specify font for all unicode characters
  (cl-loop for font in '("Apple Symbols" "Segoe UI Symbol" "Symbola" "Symbol")
           when (font-available-p font)
           return (set-fontset-font t 'symbol (font-spec :family font) nil 'prepend))

  ;; Specify font for Emoji characters
  (cl-loop for font in '("Noto Color Emoji" "Apple Color Emoji" "Segoe UI Emoji")
           when (font-available-p font)
           return (set-fontset-font t 'emoji (font-spec :family font) nil 'prepend)))

(petmacs-setup-fonts)
(add-hook 'window-setup-hook #'petmacs-setup-fonts)
(add-hook 'server-after-make-frame-hook #'petmacs-setup-fonts)
(add-hook 'after-load-theme-hook #'petmacs-setup-fonts)

(provide 'init-font)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-font.el ends here
