;; -*- lexical-binding: t; -*-

;; * ================================================================== *
;; * Tests for pdf-sync.el
;; * ================================================================== *

(require 'cl-lib)
(require 'ert)
(require 'find-func)
(require 'pdf-sync)

(ert-deftest pdf-sync-backward--source-strip-comments ()
  (should-not (cl-remove-if
               (lambda (ch)
                 (memq ch '(?\\ ?\s ?\n)))
               (append (pdf-sync-backward--source-strip-comments
                        (concat "%comment\n"
                                "     %comment\n"
                                "\\\\%comment\n"
                                "\\\\   %comment\n"
                                "      \\\\   %comment\n"
                                "      \\\\%comment\n"))
                       nil)))
  (let ((source (concat "\\%comment\n"
                        "     \\%comment\n"
                        "\\   %comment\n"
                        "      \\   %comment\n"
                        "      \\%comment\n")))
    (should (equal (pdf-sync-backward--source-strip-comments source)
                   source))))

(ert-deftest pdf-sync-backward--get-text-context ()
  (pdf-test-with-test-pdf
    (should (= 3 (length (pdf-sync-backward--get-text-context 1 0.5 0.25))))
    ;; Empty page
    (should (equal '(-1 0 nil)
                   (pdf-sync-backward--get-text-context 6 0.5 0.5)))))

(ert-deftest pdf-sync-backward--get-source-context ()
  (with-temp-buffer
    (should-not (pdf-sync-backward--get-source-context))
    (insert "\\begin{foo}\nsource\n\\end{foo}")
    (should (cl-every 'stringp (pdf-sync-backward--get-source-context)))))

(ert-deftest pdf-sync-backward--find-position ()
  (let ((context '(3 2 ("000" "1111" "222222" "333333" "4444" "55555")))
        (prefix "000 XXXX 222222 YYYY 333")
        (suffix "333 4444 XXXX"))
    (with-temp-buffer
      (insert prefix suffix)
      (should (progn (pdf-sync-backward--find-position 1 -1 context)
                     (eq (length prefix) (point)))))))

(ert-deftest pdf-sync-forward-search-autoload ()
  (let* ((source (find-library-name "pdf-sync"))
         (tmp-dir (make-temp-file "pdf-sync-autoload-" t))
         (out (expand-file-name "pdf-sync-autoloads.el" tmp-dir))
         (emacs-bin (expand-file-name invocation-name invocation-directory)))
    (unwind-protect
        (progn
          (copy-file source (expand-file-name "pdf-sync.el" tmp-dir))
          (if (fboundp 'loaddefs-generate)
              (loaddefs-generate tmp-dir out)
            (require 'autoload)
            (with-no-warnings
              (let ((generated-autoload-file out)
                    (autoload-timestamps nil)
                    (backup-inhibited t)
                    (version-control 'never))
                (write-region (autoload-rubric out "package" nil)
                              nil out nil 'silent)
                (update-directory-autoloads tmp-dir))))
          ;; Structural check of the generated autoload form.
          (let (found)
            (with-temp-buffer
              (insert-file-contents out)
              (goto-char (point-min))
              (condition-case nil
                  (while t
                    (let ((form (read (current-buffer))))
                      (when (and (eq (car-safe form) 'autoload)
                                 (equal (nth 1 form) ''pdf-sync-forward-search)
                                 (equal (nth 2 form) "pdf-sync")
                                 (nth 4 form))
                        (setq found t))))
                (end-of-file nil)))
            (should found))
          ;; Clean-process check that autoloading works before pdf-sync is loaded.
          (let ((status
                 (call-process
                  emacs-bin nil nil nil
                  "-Q" "--batch" "-L" tmp-dir
                  "--eval"
                  (prin1-to-string
                   `(progn
                      (load ,out nil t)
                      (unless (and (fboundp 'pdf-sync-forward-search)
                                   (autoloadp (symbol-function
                                               'pdf-sync-forward-search))
                                   (not (featurep 'pdf-sync)))
                        (kill-emacs 1)))))))
            (should (= 0 status))))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-forward-correlate-indirect-buffer ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-indirect-" t))
         (tex-file (expand-file-name "chapter.tex" tmp-dir))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (synctex-file (expand-file-name "main.synctex" tmp-dir))
         base-buf clone-buf queried-source)
    (unwind-protect
        (progn
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "line 1\nline 2\n" nil tex-file nil 'silent)
          (write-region
           (concat "SyncTeX Version:1\n"
                   (format "Input:1:%s/./chapter.tex\n" tmp-dir)
                   "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
           nil synctex-file nil 'silent)
          (setq base-buf (find-file-noselect tex-file)
                clone-buf (with-current-buffer base-buf
                            (clone-indirect-buffer nil nil)))
          (with-current-buffer clone-buf
            (should-not (buffer-file-name))
            (cl-letf (((symbol-function 'TeX-master-file)
                       (lambda (&rest _) pdf-file))
                      ((symbol-function 'pdf-info-synctex-forward-search)
                       (lambda (source _line _col _pdf)
                         (setq queried-source source)
                         '((page . 3) (edges . (0.1 0.2 0.3 0.4))))))
              (should (equal (pdf-sync-forward-correlate 2 0)
                             (list pdf-file 3 0.1 0.2 0.3 0.4)))
              (should (equal queried-source
                             (format "%s/./chapter.tex" tmp-dir))))))
      (when (buffer-live-p clone-buf) (kill-buffer clone-buf))
      (when (buffer-live-p base-buf) (kill-buffer base-buf))
      (let ((synctex-buf (find-buffer-visiting synctex-file)))
        (when synctex-buf (kill-buffer synctex-buf)))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-forward-search-unbuilt-server-does-not-assert ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-unbuilt-" t))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (pdf-buf (generate-new-buffer " *pdf-sync-unbuilt-pdf*"))
         (hook-ran nil)
         (pdf-sync-forward-hook (list (lambda () (setq hook-ran t)))))
    (unwind-protect
        (cl-letf (((symbol-function 'pdf-sync-forward-correlate)
                   (lambda (&rest _) (list pdf-file nil nil nil nil nil)))
                  ((symbol-function 'find-buffer-visiting)
                   (lambda (_) pdf-buf)))
          (pdf-sync-forward-search 1 0)
          (should-not hook-ran))
      (when (buffer-live-p pdf-buf) (kill-buffer pdf-buf))
      (delete-directory tmp-dir t))))
