;;; custom-lsp.el --- golang configuration -*- lexical-binding: t -*-
;;;
;;; Commentary:
;;;
;;; LSPs provide IDE like functionality - renaming variables, completion, error checking
;;; which are digested through builtin functions in our LSP client (eg - eglot-rename)
;;; or are digested by other libraries like flymake (error-checking) or corfu (completion)
;;;
;;; Code:

(use-package language-mode-info
  :straight (language-mode-info :type nil :local-repo "~/.emacs.d/lisp/lib/language-mode-info/"))

(setq eglot-save-format-alist '((python . nil)
                                (go . t)))

(defun eglot-save-format-hook ()
  "Eglot format."
  (let* ((lang (buffer-lang))
         (val (cdr (assoc-string lang eglot-save-format-alist))))
    (if val
        (progn
          (eglot-ensure)
          (eglot-format)))))

(defun setup-eglot-save-format-hook ()
  "Setup eglot format on save hook."
  (add-hook 'after-save-hook 'eglot-save-format-hook nil t))

(defun toggle-eglot-save-format-hook ()
  "Toggle eglot format on save hook."
  (interactive)
  (let* ((lang (buffer-lang))
         (rule (assoc-string lang eglot-save-format-alist)))
    (if rule
        (if (cdr rule)
            (setcdr rule nil)
          (setcdr rule t)))))

(setq eglot-save-import-alist '((python . nil)
                                (go . t)))

(defun eglot-save-import-hook ()
  "Eglot organize imports."
  (let* ((lang (buffer-lang))
         (val (cdr (assoc-string lang eglot-save-import-alist))))
    (if val
        (progn
          (eglot-ensure)
          (eglot-code-action-organize-imports (point-min) (point-max))))))

(defun setup-eglot-save-import-hook ()
  "Setup eglot organize imports on save hook."
  (add-hook 'after-save-hook 'eglot-save-import-hook nil t))

(defun toggle-eglot-save-import-hook ()
  "Toggle eglot organize imports save hook."
  (interactive)
  (let* ((lang (buffer-lang))
         (rule (assoc-string lang eglot-save-import-alist)))
    (if rule
        (if (cdr rule)
            (setcdr rule nil)
          (setcdr rule t)))))

(use-package eglot
  :defer t
  :straight (:type built-in)
  :hook
  (python-mode . eglot-ensure)
  (bash-mode . eglot-ensure)
  (go-mode . eglot-ensure)
  (js-mode . eglot-ensure)
  (prog-mode . setup-eglot-save-format-hook)
  (prog-mode . setup-eglot-save-import-hook)
  :bind (:map eglot-mode-map
              ("C-c l f" . eglot-format-buffer)
              ("C-c l F" . eglot-format)
              ("C-c l d" . eglot-find-declaration)
              ("C-c l D" . eglot-find-typeDefinition)
              ("C-c l i" . eglot-find-implementation)
              ("C-c l S" . eglot-server-menu)
              ("C-c l a" . eglot-code-actions)
              ("C-c l o" . eglot-code-action-organize-imports)
              ("C-c l k" . eglot-shutdown)
              ("C-c l K" . eglot-shutdown-all)
              ("C-c l r" . eglot-rename)
              ("C-c l x" . eglot-code-actions-quickfix)
              ("C-c l h" . eglot-momentary-inlay-hints)
              ("C-c l t f" . toggle-eglot-save-format-hook)
              ("C-c l t i" . toggle-eglot-save-import-hook))
  :config
  (which-key-add-key-based-replacements "C-c l" "lsp")
  (which-key-add-key-based-replacements "C-c l t" "toggle features")
  (add-to-list 'eglot-server-programs
               ;; '((python-mode python-ts-mode) "basedpyright-langserver" "--stdio")
               '(python-mode . ("rass" "python"))  ;; install `pipx install rassumfrassum ty ruff`
               ;; '(python-mode . ("ty" "server"))
               )

  ;; speed up eglot
  ;;
  ;; https://www.jamescherti.com/emacs-eglot-performance/
  (setq eglot-autoshutdown t ;; shut down after killing last managed buffer
        eglot-sync-connect nil ;; don't block emeacs while lsp initializes
        eglot-events-buffer-config '(:size 0 :format short) ;; disable event logging
        eglot-max-file-watches 5000 ;; limit number of files eglot watches
        eglot-report-progress nil ;; silence long-running process notifications
        eglot-code-action-indications nil) ;; disable automatic code action indicators to reduce background polling

  ;; don't use these eglot server features
  (setq eglot-ignored-server-capabilities '(:documentHighlightProvider   ;; remove bold from occurrences of variable under cursor and type hints
                                            :inlayHintProvider ;; no need for type annotations
                                            :semanticTokensProvider)) ;; allow treesitter to handle fontification
  ;; workspace configuration
  (setq-default eglot-workspace-configuration
                '(:pylsp (:plugins (:jedi_completion (:include_params t
                                                                      :fuzzy t)
                                                     :pylint (:enabled :json-false)))
                         :ty (:diagnosticMode "workspace")
                         :gopls (:usePlaceholders t))))

(provide 'custom-lsp)
;;; custom-lsp.el ends here
