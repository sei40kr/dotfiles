(require "helix/editor.scm")
(require "helix/misc.scm")
(require (prefix-in helix. "helix/commands.scm"))

(provide rename-file)

;;@doc
;; Rename File
(define (rename-file)
  (define path (editor-document->path (editor->doc-id (editor-focus))))
  (when path
    (push-component!
     (prompt (string-append "Rename " path " to: ")
             (lambda (new-path)
               (unless (equal? new-path "")
                 (helix.move new-path)))))))
