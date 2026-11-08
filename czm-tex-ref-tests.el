;;; czm-tex-ref-tests.el --- Tests for czm-tex-ref  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'czm-tex-ref)

(defmacro czm-tex-ref-tests--with-document (file contents &rest body)
  "Visit FILE in a temporary LaTeX buffer containing CONTENTS, then run BODY."
  (declare (indent 2) (debug t))
  `(with-temp-buffer
     (setq buffer-file-name ,file
           major-mode 'latex-mode)
     (insert ,contents)
     (goto-char (point-max))
     (let ((inhibit-message t))
       ,@body)))

(ert-deftest czm-tex-ref-tests-add-after-combined-usepackage ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\documentclass{article}\n  \\usepackage{amsmath, xr-hyper} % comment\n\\begin{document}\n\\end{document}\n"
    (czm-tex-ref--ensure-externaldocument "/tmp/project/source.tex")
    (should
     (equal (buffer-string)
            "\\documentclass{article}\n  \\usepackage{amsmath, xr-hyper} % comment\n\\externaldocument{source}\n\\begin{document}\n\\end{document}\n"))))

(ert-deftest czm-tex-ref-tests-add-after-last-externaldocument ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\usepackage{xr}\n  \\externaldocument{first}\n\\externalcitedocument{second}\n\\begin{document}\n"
    (czm-tex-ref--ensure-externaldocument "/tmp/project/source.tex")
    (should
     (equal (buffer-string)
            "\\usepackage{xr}\n  \\externaldocument{first}\n\\externalcitedocument{second}\n\\externaldocument{source}\n\\begin{document}\n"))))

(ert-deftest czm-tex-ref-tests-yank-reuses-externalcitedocument-prefix ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\usepackage{xr}\n\\externalcitedocument[other-]{source}\n\\begin{document}\n"
    (czm-tex-ref--yank-handler
     (propertize "\\eqref{answer}"
                 'czm-tex-ref-source "/tmp/project/source.tex"))
    (should-not (string-match-p "\\\\externaldocument" (buffer-string)))
    (should (string-suffix-p "\\eqref{other-answer}" (buffer-string)))))

(ert-deftest czm-tex-ref-tests-add-package-when-needed ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\documentclass{article}\n% \\usepackage{xr}\n% \\externaldocument{source}\n\\begin{document}\n\\externaldocument{source}\n"
    (czm-tex-ref--ensure-externaldocument "/tmp/project/source.tex")
    (should
     (equal (buffer-string)
            "\\documentclass{article}\n% \\usepackage{xr}\n% \\externaldocument{source}\n\\usepackage{xr-hyper}\n\\externaldocument{source}\n\n\\begin{document}\n\\externaldocument{source}\n"))))

(ert-deftest czm-tex-ref-tests-recognize-indented-prefixed-declaration ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\usepackage{xr}\n  \\externaldocument[pfx:][nocite]{../source}\n\\begin{document}\n"
    (let ((original (buffer-string)))
      (should
       (equal (plist-get
               (czm-tex-ref--ensure-externaldocument "/tmp/source.tex")
               :prefix)
              "pfx:"))
      (should (equal (buffer-string) original)))))

(ert-deftest czm-tex-ref-tests-do-not-declare-current-file ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/new.tex"
      "\\begin{document}\n"
    ;; The file need not exist for two identical names to compare equal.
    (should-not (czm-tex-ref--ensure-externaldocument
                 "/tmp/project/new.tex"))
    (should (equal (buffer-string) "\\begin{document}\n"))))

(ert-deftest czm-tex-ref-tests-do-nothing-without-preamble ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "A fragment containing \\ref{label}."
    (should-not (czm-tex-ref--ensure-externaldocument
                 "/tmp/project/source.tex"))
    (should (equal (buffer-string) "A fragment containing \\ref{label}."))))

(ert-deftest czm-tex-ref-tests-yank-uses-existing-prefix ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/target.tex"
      "\\usepackage{xr}\n\\externaldocument[other-]{source}\n\\begin{document}\n"
    (czm-tex-ref--yank-handler
     (propertize "\\eqref{answer}"
                 'czm-tex-ref-source "/tmp/project/source.tex"))
    (should (string-suffix-p "\\eqref{other-answer}" (buffer-string)))))

(ert-deftest czm-tex-ref-tests-yank-undo-removes-added-declaration ()
  (let ((original "\\documentclass{article}\n\\begin{document}\n\\end{document}\n"))
    (czm-tex-ref-tests--with-document "/tmp/project/target.tex" original
      (let ((beg (copy-marker (point))))
        (czm-tex-ref--yank-handler
         (propertize "\\ref{answer}"
                     'czm-tex-ref-source "/tmp/project/source.tex"))
        (should (functionp yank-undo-function))
        (funcall yank-undo-function beg (point))
        (should (equal (buffer-string) original))))))

(ert-deftest czm-tex-ref-tests-propertize-ref-records-file ()
  (czm-tex-ref-tests--with-document "/tmp/project/source.tex" ""
    (let ((ref (czm-tex-ref--propertize-ref "\\ref{answer}")))
      (should
       (equal (get-text-property 0 'czm-tex-ref-source ref)
              "/tmp/project/source.tex"))
      (should
       (equal (car (get-text-property 0 'yank-handler ref))
              #'czm-tex-ref--yank-handler)))))


(ert-deftest czm-tex-ref-tests-propertize-ref-records-master-file ()
  (czm-tex-ref-tests--with-document "/tmp/project/sub/chapter.tex" ""
    (setq-local TeX-master "../main")
    (should
     (equal (get-text-property
             0 'czm-tex-ref-source (czm-tex-ref--propertize-ref "\\ref{a}"))
            "/tmp/project/main.tex"))))

(ert-deftest czm-tex-ref-tests-yank-within-same-document ()
  (czm-tex-ref-tests--with-document
      "/tmp/project/sub/other.tex"
      "\\documentclass{article}\n\\begin{document}\n"
    (setq-local TeX-master "../main")
    (czm-tex-ref--yank-handler
     (propertize "\\ref{answer}"
                 'czm-tex-ref-source "/tmp/project/main.tex"))
    (should
     (equal (buffer-string)
            "\\documentclass{article}\n\\begin{document}\n\\ref{answer}"))))


(ert-deftest czm-tex-ref-tests-label-on-opening-or-following-line ()
  (dolist (contents '("\\begin{proposition}[Identification and $L^2$ bound]\\label{prop:existing}\nBody"
                      "\\begin{proposition}[Identification and $L^2$ bound]\n  \\label{prop:existing}\nBody"
                      "\\begin{proposition}\n\t\\label{prop:existing}"
                      "\\begin{proposition}\\label{prop:existing}\n\\label{prop:other}"))
    (czm-tex-ref-tests--with-document "/tmp/source.tex" contents
      (let ((kill-ring nil)
            (czm-tex-ref-insert-label-function
             (lambda () (ert-fail "Should reuse the existing label"))))
        (cl-letf (((symbol-function 'czm-tex-ref--label-candidates)
                   (lambda (&rest _) '("candidate")))
                  ((symbol-function 'consult--location-state) (lambda (_) nil))
                  ((symbol-function 'consult--read)
                   (lambda (&rest _) (goto-char (point-min))))
                  ((symbol-function 'LaTeX-current-environment)
                   (lambda (&rest _) "proposition")))
          (czm-tex-ref-label)
          (should (equal (substring-no-properties (car kill-ring))
                         "\\ref{prop:existing}"))
          (should (equal (buffer-string) contents)))))))

(ert-deftest czm-tex-ref-tests-label-does-not-search-environment-body ()
  (dolist (tail '("\n% \\label{other}"
                  "\n\\begin{equation}\\label{other}"
                  "\nText \\label{other}"
                  "\n\n\\label{other}"
                  ""))
    (let ((contents (concat "\\begin{proposition}" tail)))
      (czm-tex-ref-tests--with-document "/tmp/source.tex" contents
        (let ((kill-ring nil)
              (czm-tex-ref-insert-label-function
               (lambda () (insert "\\label{new}") "new")))
          (cl-letf (((symbol-function 'czm-tex-ref--label-candidates)
                     (lambda (&rest _) '("candidate")))
                    ((symbol-function 'consult--location-state) (lambda (_) nil))
                    ((symbol-function 'consult--read)
                     (lambda (&rest _) (goto-char (point-min))))
                    ((symbol-function 'LaTeX-current-environment)
                     (lambda (&rest _) "proposition")))
            (czm-tex-ref-label)
            (should (equal (substring-no-properties (car kill-ring)) "\\ref{new}"))
            (should (equal (buffer-string)
                           (concat "\\begin{proposition}\\label{new}" tail)))))))))

(ert-deftest czm-tex-ref-tests-display-candidates ()
  (dolist (case '(("\\[\n x\n\\]" t)
                  ("  \\[ x \\]" t)
                  ("Text \\[ x \\]" t)
                  ("% \\[" nil)
                  ("\\\\[" nil)
                  ("\\]" nil)))
    (with-temp-buffer
      (LaTeX-mode)
      (insert (car case))
      (goto-char (point-min))
      (should (eq (not (null (czm-tex-ref--line-for-label-p))) (cadr case))))
    (with-temp-buffer
      (LaTeX-mode)
      (insert (car case))
      (goto-char (point-min))
      (let ((czm-tex-ref-labelable-environments '("theorem")))
        (should-not (czm-tex-ref--line-for-label-p))))))

(ert-deftest czm-tex-ref-tests-label-bracketed-display ()
  (dolist (case '(("\\[\n  x\n\\]"
                   "\\begin{equation}\\label{new}\n  x\n\\end{equation}")
                  ("  \\[ x \\]"
                   "  \\begin{equation}\\label{new} x \\end{equation}")
                  ("\\[ % comment\n x % \\]\n\\]"
                   "\\begin{equation}\\label{new} % comment\n x % \\]\n\\end{equation}")
                  ("\\[\\label{new}\n x\n\\]"
                   "\\begin{equation}\\label{new}\n x\n\\end{equation}")
                  ("\\[\n  \\label{new}\n x\n\\]"
                   "\\begin{equation}\n  \\label{new}\n x\n\\end{equation}")))
    (with-temp-buffer
      (LaTeX-mode)
      (insert (car case))
      (let ((kill-ring nil)
            (czm-tex-ref-insert-label-function
             (lambda ()
               (should (equal (LaTeX-current-environment) "equation"))
               (insert "\\label{new}")
               "new")))
        (cl-letf (((symbol-function 'consult--location-state) (lambda (_) nil))
                  ((symbol-function 'consult--read)
                   (lambda (candidates &rest _)
                     (should candidates)
                     (goto-char (point-min)))))
          (czm-tex-ref-label)
          (should (equal (buffer-string) (cadr case)))
          (should (equal (substring-no-properties (car kill-ring))
                         "\\eqref{new}")))))))

(ert-deftest czm-tex-ref-tests-unclosed-display-is-unchanged ()
  (dolist (contents '("\\[ x" "\\[ x\n% \\]" "\\[ x\n\\[ y \\]"))
    (with-temp-buffer
      (LaTeX-mode)
      (insert contents)
      (goto-char (point-min))
      (should-error (czm-tex-ref--number-display) :type 'user-error)
      (should (equal (buffer-string) contents)))))

(defmacro czm-tex-ref-tests--with-multifile-document (&rest body)
  "Run BODY visiting chapter two of a temporary multifile document.
The master file main.tex inputs ch1.tex and ch2.tex, each of which
begins with an unlabeled equation."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "czm-tex-ref" t)))
          (enable-local-variables :all)
          (reftex-save-parse-info nil)
          (inhibit-message t)
          (buffers nil))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "main.tex" dir)
             (insert "\\documentclass{article}\n\\begin{document}\n"
                     "\\input{ch1}\n\\input{ch2}\n\\end{document}\n"))
           (dolist (name '("ch1" "ch2"))
             (with-temp-file (expand-file-name (concat name ".tex") dir)
               (insert "\\begin{equation}\n  x\n\\end{equation}\n"
                       "%%% Local Variables:\n%%% TeX-master: \"main\"\n"
                       "%%% End:\n")))
           (with-current-buffer
               (find-file-noselect (expand-file-name "ch2.tex" dir))
             (setq buffers (czm-tex-ref--document-buffers))
             ,@body))
       (dolist (buffer buffers)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(ert-deftest czm-tex-ref-tests-chapter-yank-uses-master-prefix ()
  (czm-tex-ref-tests--with-multifile-document
    (let ((master (car buffers))
          (chapter (current-buffer)))
      ;; The declaration exists only in the unsaved master buffer.
      (with-current-buffer master
        (goto-char (point-min))
        (forward-line 1)
        (insert "\\usepackage{xr}\n\\externaldocument[ext-]{outside}\n"))
      (let ((original (with-current-buffer master (buffer-string)))
            (master-point (with-current-buffer master (point))))
        (goto-char (point-min))
        (let ((kill-ring (list (propertize
                               "\\ref{answer}"
                               'yank-handler (list #'czm-tex-ref--yank-handler)
                               'czm-tex-ref-source
                               (expand-file-name "outside.tex" dir)))))
          (yank))
        (should (eq (current-buffer) chapter))
        (should (string-prefix-p "\\ref{ext-answer}" (buffer-string)))
        (with-current-buffer master
          (should (equal (buffer-string) original))
          (should (= (point) master-point)))))))

(ert-deftest czm-tex-ref-tests-chapter-yank-pop-removes-master-declaration ()
  (czm-tex-ref-tests--with-multifile-document
    (let* ((master (car buffers))
           (chapter (current-buffer))
           (original (buffer-string))
           (master-original (with-current-buffer master (buffer-string)))
           (kill-ring (list (propertize
                            "\\ref{answer}"
                            'yank-handler (list #'czm-tex-ref--yank-handler)
                            'czm-tex-ref-source
                            (expand-file-name "outside.tex" dir))
                           "replacement")))
      (goto-char (point-min))
      (yank)
      (should (eq (current-buffer) chapter))
      (should (equal (buffer-string) (concat "\\ref{answer}" original)))
      (with-current-buffer master
        (should (string-match-p
                 (regexp-quote "\\externaldocument{outside}\n")
                 (buffer-string)))
        ;; Cleanup must also work when the master has since been narrowed.
        (narrow-to-region (point-max) (point-max)))
      (let ((last-command 'yank))
        (yank-pop 1))
      (should (eq (current-buffer) chapter))
      (should (equal (buffer-string) (concat "replacement" original)))
      (with-current-buffer master
        (should (buffer-narrowed-p))
        (widen)
        (should (equal (buffer-string) master-original))))))

(ert-deftest czm-tex-ref-tests-document-candidates ()
  (czm-tex-ref-tests--with-multifile-document
    (should (equal (mapcar (lambda (buffer)
                             (file-name-nondirectory (buffer-file-name buffer)))
                           buffers)
                   '("main.tex" "ch1.tex" "ch2.tex")))
    (let ((candidates (czm-tex-ref--label-candidates 1 buffers)))
      ;; Identical lines in different files remain distinct candidates.
      (should (= (length (delete-dups (copy-sequence candidates))) 2))
      (should (equal (mapcar (lambda (cand)
                               (czm-tex-ref--group-by-buffer cand nil))
                             candidates)
                     '("ch2.tex" "ch1.tex"))))))

(ert-deftest czm-tex-ref-tests-search-document ()
  (czm-tex-ref-tests--with-multifile-document
    (let* ((chapter (current-buffer))
           (first (cadr buffers))
           (consult-buffer-filter '("ch1"))
           (czm-tex-ref-document-buffer-filter nil)
           query)
      (insert "Unsaved search text\n")
      (kill-buffer first)
      (setq buffers (delq first buffers))
      (cl-letf (((symbol-function 'consult-line-multi)
                 (lambda (arg) (setq query arg))))
        (czm-tex-ref-search-document)
        (setq buffers (apply #'consult--buffer-query query))
        (should (equal (mapcar (lambda (buffer)
                                (file-name-nondirectory
                                 (buffer-file-name buffer)))
                              buffers)
                       '("main.tex" "ch1.tex" "ch2.tex")))
        (should (eq (caddr buffers) chapter))
        (should (buffer-modified-p chapter))
        (should (string-match-p "Unsaved search text" (buffer-string)))
        (let ((czm-tex-ref-document-buffer-filter
               (lambda (buffer) (eq buffer chapter))))
          (czm-tex-ref-search-document)
          (should (equal (apply #'consult--buffer-query query)
                         (list chapter))))
        (let ((czm-tex-ref-document-buffer-filter #'ignore))
          (should-error (czm-tex-ref-search-document) :type 'user-error))))))

(ert-deftest czm-tex-ref-tests-narrow-to-file ()
  (czm-tex-ref-tests--with-multifile-document
    (let* ((narrow (czm-tex-ref--buffer-narrow buffers))
           (candidates (czm-tex-ref--label-candidates 1 buffers))
           (consult--narrow ?2))
      (should (equal (plist-get narrow :keys)
                     '((?1 . "main.tex") (?2 . "ch1.tex") (?3 . "ch2.tex"))))
      (should (equal (mapcar (lambda (cand)
                               (czm-tex-ref--group-by-buffer cand nil))
                             (seq-filter (plist-get narrow :predicate)
                                         candidates))
                     '("ch1.tex"))))))

(ert-deftest czm-tex-ref-tests-label-in-other-file ()
  (czm-tex-ref-tests--with-multifile-document
    (let ((kill-ring nil)
          (ch1 (find-buffer-visiting (expand-file-name "ch1.tex" dir)))
          (czm-tex-ref-insert-label-function
           (lambda () (insert "\\label{new}") "new")))
      (goto-char (point-max))
      (cl-letf (((symbol-function 'consult--read)
                 (lambda (candidates &rest _)
                   (should (= (length candidates) 2))
                   (with-current-buffer ch1 (copy-marker (point-min))))))
        (czm-tex-ref-label '(16)))
      (should (equal (substring-no-properties (car kill-ring))
                     "\\eqref{new}"))
      (should (equal (get-text-property 0 'czm-tex-ref-source (car kill-ring))
                     (expand-file-name "main.tex" dir)))
      (with-current-buffer ch1
        (should (string-prefix-p "\\begin{equation}\\label{new}\n"
                                 (buffer-string))))
      (should-not (buffer-modified-p))
      (should (= (point) (point-max))))))

(ert-deftest czm-tex-ref-tests-selection-does-not-switch-buffer ()
  (czm-tex-ref-tests--with-multifile-document
    (let* ((ch2 (current-buffer))
           (ch1 (find-buffer-visiting (expand-file-name "ch1.tex" dir)))
           (state (czm-tex-ref--preview-state
                   (czm-tex-ref--label-candidates 1 buffers))))
      (switch-to-buffer ch2)
      (funcall state 'return (with-current-buffer ch1
                               (copy-marker (point-min))))
      (should (eq (window-buffer) ch2))
      (should (eq (current-buffer) ch2)))))

(ert-deftest czm-tex-ref-tests-bib-uncached-entry ()
  (with-temp-buffer
    (bibtex-mode)
    ;; Field-like text in the last field confuses BibTeX's backward search
    ;; if the cached display field is inserted from the end of the entry.
    (insert "@article{test,\n author = {Someone},\n title = {A title},\n year = {2026},\n abstract = {x, y=6}\n}\n")
    (let ((candidates (czm-tex-ref--bib-candidates-from-buffer)))
      (should (= (length candidates) 1))
      (should (string-prefix-p "(2026) Someone - A title" (car candidates)))
      (goto-char (point-min))
      (should (equal (cdr (assoc "display-string" (bibtex-parse-entry t)))
                     "(2026) Someone - A title"))
      (should (= (length (czm-tex-ref--bib-candidates-from-buffer)) 1)))))

(provide 'czm-tex-ref-tests)
;;; czm-tex-ref-tests.el ends here
