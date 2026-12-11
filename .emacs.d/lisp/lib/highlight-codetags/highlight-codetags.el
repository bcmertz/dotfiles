;;; highlight-codetags.el --- highlight code tags -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; highlight TODO, FIXME, etc
;;;
;;; source: https://www.jamescherti.com/emacs-highlight-keywords-like-todo-fixme-note/
;;;
;;; Code:

(defvar highlight-codetags-keywords
  '(("\\<\\(TODO\\|FIXME\\|BUG\\|XXX\\)\\>" 1 font-lock-warning-face prepend)
    ("\\<\\(NOTE\\|HACK\\)\\>" 1 font-lock-doc-face prepend)))

;;;###autoload
(define-minor-mode highlight-codetags-mode
  "Highlight codetags like TODO, FIXME..."
  :global nil
  (if highlight-codetags-mode
      (font-lock-add-keywords nil highlight-codetags-keywords)
    (font-lock-remove-keywords nil highlight-codetags-keywords))

  ;; Fontify the current buffer
  (when (bound-and-true-p font-lock-mode)
    (if (fboundp 'font-lock-flush)
        (font-lock-flush)
      (with-no-warnings (font-lock-fontify-buffer)))))

(provide 'highlight-codetags)
;;; highlight-codetags.el ends here
