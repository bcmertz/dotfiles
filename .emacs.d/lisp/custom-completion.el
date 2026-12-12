;;; custom-completion.el --- completion configuration -*- lexical-binding: t -*-
;;;
;;; Commentary:
;;;
;;; completion, documentation, and yasnippet
;;;
;;; Code:

(use-package util-funcs
  :straight (util-funcs :type nil :local-repo "~/.emacs.d/lisp/lib/util-funcs/"))

(setq completion-ignore-case t)
(setq tab-always-indent t)
(global-set-key [backtab] 'completion-at-point) ;; backtab triggers completion

;;;;;;;;;;;;;;;;;;;;;;;; Completion ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package corfu
  :after eldoc
  :straight (corfu :files (:defaults "extensions/*")
                   :includes (corfu-popupinfo
                              corfu-info
                              corfu-history))
  :config
  (setq corfu-separator ?\s)             ;; Orderless field separator - space
  (setq corfu-popupinfo-delay 0.2)
  (setq corfu-preview-current nil)       ;; don't fill in selection cursor is on until enter

  (defun corfu-move-to-minibuffer ()
    (interactive)
    (pcase completion-in-region--data
      (`(,beg ,end ,table ,pred ,extras)
       (let ((completion-extra-properties extras)
             completion-cycle-threshold completion-cycling)
         (consult-completion-in-region beg end table pred)))))

  (add-to-list 'corfu-continue-commands #'corfu-move-to-minibuffer)

  :bind
  ;; Configure SPC for separator insertion, plays nicely with orderless for completion
  (:map corfu-map (("SPC" . corfu-insert-separator)
                   ("M-g" . corfu-info-location)
                   ("M-h" . corfu-info-documentation)
                   ("M-<return>" . corfu-move-to-minibuffer)
                   ("<next>" . corfu-scroll-up)
                   ("<prior>" . corfu-scroll-down)))
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode)
  (corfu-history-mode)
  (eldoc-add-command #'corfu-insert))

(if-gui nil
        (use-package corfu-terminal
          :init
          (corfu-terminal-mode +1)))

;; additional completion extensions
(use-package cape
  :init
  ;; Add `completion-at-point-functions', used by `completion-at-point'.
  ;; NOTE: The order matters!
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-dict)
  ;; (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  ;; (add-to-list 'completion-at-point-functions #'cape-elisp-block)
  ;; (add-to-list 'completion-at-point-functions #'cape-history)
  ;; (add-to-list 'completion-at-point-functions #'cape-keyword)
  ;; (add-to-list 'completion-at-point-functions #'cape-tex)
  ;; (add-to-list 'completion-at-point-functions #'cape-sgml)
  ;; (add-to-list 'completion-at-point-functions #'cape-rfc1345)
  ;; (add-to-list 'completion-at-point-functions #'cape-abbrev)
  ;; (add-to-list 'completion-at-point-functions #'cape-symbol)
  ;; (add-to-list 'completion-at-point-functions #'cape-line)
  :config
  ;; when using cape-dict, setup separate popup with dictionary info
  (defun text--company-doc-buffer (word)
    "Create and return a buffer containing the definition of WORD."
    (with-current-buffer (get-buffer-create "*word-definition*")
      (erase-buffer)
      (fundamental-mode)
      (when word
        (save-excursion
          (insert (shell-command-to-string (format "dict %s" word)))))
      (current-buffer)))

  (setq cape--dict-properties (append cape--dict-properties
                                      (list :company-doc-buffer 'text--company-doc-buffer))))

;; completion style - allow space separated `search terms'
(use-package orderless
  :init
  (setq completion-styles '(orderless)
        completion-category-defaults nil
        completion-category-overrides '((file (styles . (partial-completion))))))

;; builtin arglist and variable docstrings info in echo area
(use-package eldoc
  :straight (:type built-in)
  :config
  (setq eldoc-idle-delay 0.2)
  :init
  (global-eldoc-mode))

;; snippets
(use-package yasnippet
  :defer t
  :init
  (advice-add 'yas-reload-all :around #'silence-function-messages) ;; remove yas messages while reloading
  (yas-minor-mode)
  :bind
  (:map yas-minor-mode-map
        ("C-c &" . nil)
        ("C-c y i" . yas-insert-snippet)
        ("C-c y n" . yas-new-snippet)
        ("C-c y v" . yas-visit-snippet-file))
  :config
  (which-key-add-key-based-replacements "C-c y" "yasnippet")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/sh-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/js-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/go-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/web-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/python-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/org-mode")
  (add-to-list 'yas-snippet-dirs "~/.emacs.d/snippets/emacs-lisp-mode")
  (yas-global-mode 1))

(provide 'custom-completion)
;;; custom-completion.el ends here
