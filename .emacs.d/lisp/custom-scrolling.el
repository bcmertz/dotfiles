;;; custom-scrolling.el --- custom scrolling -*- lexical-binding: t -*-
;;;
;;; Commentary:
;;;
;;; customize scrolling behavior
;;;
;;; Code:

;; truncate long lines l/r horizontal scrolling
;; default for prog-mode, set differently for text-mode based modes
(set-default 'truncate-lines t)

;; mouse smooth scrolling
(use-package pixel-scroll-precision
  :defer t
  :straight (:type built-in)
  :init
  (pixel-scroll-precision-mode t)
  :config
  (setq pixel-scroll-precision-interpolate-page nil))

;; cursor scrolling
(setq scroll-margin 1
      scroll-step 1
      scroll-conservatively 10000
      scroll-preserve-screen-position 1)

;; cursor horizontal scrolling
(setq auto-hscroll-mode t
      ;; how close to the edge of the window before the window is scrolled
      hscroll-margin 2
      ;; how many columns to scroll the window
      hscroll-step 1)

;; mouse horizontal scrolling
(mouse-wheel-mode t)
(setq mouse-wheel-tilt-scroll t
      mouse-wheel-flip-direction t
      mouse-wheel-scroll-amount-horizontal 1
      mouse-wheel-progressive-speed nil)

;; scrolling without changing the cursor
;; https://github.com/clarete/emacs.d/blob/main/README.org
(global-set-key (kbd "M-n") (lambda () (interactive) (scroll-up 1)))
(global-set-key (kbd "M-p") (lambda () (interactive) (scroll-down 1)))

;; scrolling without changing the cursor
;; https://github.com/clarete/emacs.d/blob/main/README.org
(global-set-key (kbd "M-S-n") (lambda () (interactive) (scroll-all-scroll-up-all 1)))
(global-set-key (kbd "M-S-p") (lambda () (interactive) (scroll-all-scroll-down-all 1)))

;; toggle scroll all mode
(defun toggle-scroll-all ()
  "Toggle `scroll-all-mode'."
  (interactive)
  (if (eq scroll-all-mode t)
      (scroll-all-mode -1)
    (scroll-all-mode 1)))

(global-set-key (kbd "C-c t s") 'toggle-scroll-all)


(provide 'custom-scrolling)
;;; custom-scrolling.el ends here
