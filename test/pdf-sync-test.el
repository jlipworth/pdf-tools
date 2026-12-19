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

(ert-deftest pdf-sync-synctex-file-name-no-buffer-leak-and-cache ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-synctex-" t))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (synctex-file (expand-file-name "main.synctex" tmp-dir))
         (main-tex (expand-file-name "main.tex" tmp-dir))
         (sub-dir (expand-file-name "chapters" tmp-dir))
         (chap-tex (expand-file-name "ch1.tex" sub-dir))
         (missing-tex (expand-file-name "other.tex" tmp-dir))
         (pdf-sync--synctex-input-cache nil))
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "% main\n" nil main-tex nil 'silent)
          (write-region "% ch1\n" nil chap-tex nil 'silent)
          (write-region "% other\n" nil missing-tex nil 'silent)
          (write-region
           (concat "SyncTeX Version:1\n"
                   (format "Input:1:%s/./main.tex\n" tmp-dir)
                   "Input:2:./chapters/ch1.tex\n"
                   "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
           nil synctex-file nil 'silent)
          (let ((reads 0)
                (orig-insert (symbol-function 'insert-file-contents)))
            (cl-letf (((symbol-function 'insert-file-contents)
                       (lambda (&rest args)
                         (when (equal (car args) synctex-file)
                           (setq reads (1+ reads)))
                         (apply orig-insert args))))
              ;; Non-string filename returns nil safely.
              (should-not (pdf-sync-synctex-file-name nil pdf-file))
              ;; First call parses file and resolves ./ relative and dotted paths.
              (should (equal (pdf-sync-synctex-file-name main-tex pdf-file)
                             (format "%s/./main.tex" tmp-dir)))
              (should (= reads 1))
              ;; No file-visiting buffer is left open for the SyncTeX database.
              (should-not (find-buffer-visiting synctex-file))
              ;; Second call for another file hits the cache without re-reading.
              (should (equal (pdf-sync-synctex-file-name chap-tex pdf-file)
                             "./chapters/ch1.tex"))
              (should (= reads 1))
              ;; Unreferenced file returns nil and hits the cache.
              (should-not (pdf-sync-synctex-file-name missing-tex pdf-file))
              (should (= reads 1))
              ;; Updating the SyncTeX file invalidates the cache.
              (write-region
               (concat "SyncTeX Version:1\n"
                       (format "Input:1:%s/./main.tex\n" tmp-dir)
                       "Input:2:./chapters/ch1.tex\n"
                       (format "Input:3:%s\n" missing-tex)
                       "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
               nil synctex-file nil 'silent)
              (set-file-times synctex-file
                              (time-add (current-time) (seconds-to-time 2)))
              (should (equal (pdf-sync-synctex-file-name missing-tex pdf-file)
                             missing-tex))
              (should (= reads 2))
              (should-not (find-buffer-visiting synctex-file)))))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-synctex-file-name-symlink-invalidation ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-symlink-" t))
         (build-dir (expand-file-name "build" tmp-dir))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (target-synctex (expand-file-name "main.synctex" build-dir))
         (link-synctex (expand-file-name "main.synctex" tmp-dir))
         (main-tex (expand-file-name "main.tex" tmp-dir))
         (chap-tex (expand-file-name "chap.tex" tmp-dir))
         (pdf-sync--synctex-input-cache nil))
    (unwind-protect
        (progn
          (make-directory build-dir t)
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "% main\n" nil main-tex nil 'silent)
          (write-region "% chap\n" nil chap-tex nil 'silent)
          (write-region
           (concat "SyncTeX Version:1\n"
                   "Input:1:./main.tex\n"
                   "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
           nil target-synctex nil 'silent)
          (make-symbolic-link target-synctex link-synctex)
          ;; Relative path resolves against symlink's directory, not build/.
          (should (equal (pdf-sync-synctex-file-name main-tex pdf-file)
                         "./main.tex"))
          (should-not (pdf-sync-synctex-file-name chap-tex pdf-file))
          ;; Updating the symlink target invalidates the cache even though
          ;; the symlink's own attributes do not change.
          (write-region
           (concat "SyncTeX Version:1\n"
                   "Input:1:./main.tex\n"
                   "Input:2:./chap.tex\n"
                   "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
           nil target-synctex nil 'silent)
          (set-file-times target-synctex
                          (time-add (current-time) (seconds-to-time 2)))
          (should (equal (pdf-sync-synctex-file-name chap-tex pdf-file)
                         "./chap.tex")))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-synctex-file-name-identical-size-mtime-replacement ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-atomic-" t))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (synctex-file (expand-file-name "main.synctex" tmp-dir))
         (staging-file (expand-file-name "main.synctex.tmp" tmp-dir))
         (tex-a (expand-file-name "aaa.tex" tmp-dir))
         (tex-b (expand-file-name "bbb.tex" tmp-dir))
         (fixed-time (seconds-to-time 1700000000))
         (pdf-sync--synctex-input-cache nil))
    (unwind-protect
        (progn
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "% a\n" nil tex-a nil 'silent)
          (write-region "% b\n" nil tex-b nil 'silent)
          (write-region
           "SyncTeX Version:1\nInput:1:./aaa.tex\nOutput:pdf\n"
           nil synctex-file nil 'silent)
          (set-file-times synctex-file fixed-time)
          (should (equal (pdf-sync-synctex-file-name tex-a pdf-file)
                         "./aaa.tex"))
          ;; Replace via rename with exact same byte length and mtime.
          (write-region
           "SyncTeX Version:1\nInput:1:./bbb.tex\nOutput:pdf\n"
           nil staging-file nil 'silent)
          (set-file-times staging-file fixed-time)
          (rename-file staging-file synctex-file t)
          (should (equal (pdf-sync-synctex-file-name tex-b pdf-file)
                         "./bbb.tex")))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-synctex-file-name-gzip-corrupt-and-compression-toggle ()
  (skip-unless (executable-find "gzip"))
  (let* ((tmp-dir (make-temp-file "pdf-sync-synctex-gz-" t))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (synctex-raw (expand-file-name "main.synctex" tmp-dir))
         (synctex-gz (expand-file-name "main.synctex.gz" tmp-dir))
         (main-tex (expand-file-name "main.tex" tmp-dir))
         (pdf-sync--synctex-input-cache nil)
         (was-auto-compr auto-compression-mode))
    (unwind-protect
        (progn
          (unless was-auto-compr (auto-compression-mode 1))
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "% main\n" nil main-tex nil 'silent)
          ;; Corrupt gzip file returns nil without signaling or caching.
          (let ((file-name-handler-alist nil))
            (write-region "corrupt-gzip-bytes" nil synctex-gz nil 'silent))
          (should-not (pdf-sync-synctex-file-name main-tex pdf-file))
          (should-not pdf-sync--synctex-input-cache)
          ;; Replacing with a valid gzipped SyncTeX file recovers cleanly.
          (write-region
           (concat "SyncTeX Version:1\n"
                   (format "Input:1:%s/./main.tex\n" tmp-dir)
                   "Output:pdf\nContent:\n{1\n}\nPostamble:\n")
           nil synctex-raw nil 'silent)
          (should (= 0 (call-process "gzip" nil nil nil "-f" synctex-raw)))
          ;; Reading while auto-compression-mode is off must not poison cache.
          (auto-compression-mode -1)
          (should-not (pdf-sync-synctex-file-name main-tex pdf-file))
          (should-not pdf-sync--synctex-input-cache)
          ;; Re-enabling auto-compression-mode succeeds without leaking a buffer.
          (auto-compression-mode 1)
          (should (equal (pdf-sync-synctex-file-name main-tex pdf-file)
                         (format "%s/./main.tex" tmp-dir)))
          (should-not (find-buffer-visiting synctex-gz)))
      (if was-auto-compr
          (auto-compression-mode 1)
        (auto-compression-mode -1))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-synctex-file-name-cache-eviction ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-evict-" t))
         (pdf-sync--synctex-input-cache nil)
         (pdf-sync--synctex-input-cache-limit 2))
    (unwind-protect
        (progn
          (dotimes (i 3)
            (let* ((sub (expand-file-name (format "doc%d" i) tmp-dir))
                   (pdf (expand-file-name "main.pdf" sub))
                   (synctex (expand-file-name "main.synctex" sub))
                   (tex (expand-file-name "main.tex" sub)))
              (make-directory sub t)
              (write-region "%PDF-1.4\n" nil pdf nil 'silent)
              (write-region "% tex\n" nil tex nil 'silent)
              (write-region
               "SyncTeX Version:1\nInput:1:./main.tex\nOutput:pdf\n"
               nil synctex nil 'silent)
              (should (equal (pdf-sync-synctex-file-name tex pdf)
                             "./main.tex"))))
          (should (= 2 (length pdf-sync--synctex-input-cache)))
          (should-not (assoc (expand-file-name "doc0/main.synctex" tmp-dir)
                             pdf-sync--synctex-input-cache)))
      (delete-directory tmp-dir t))))

(ert-deftest pdf-sync-synctex-file-name-case-fold-independent ()
  (let* ((tmp-dir (make-temp-file "pdf-sync-case-" t))
         (pdf-file (expand-file-name "main.pdf" tmp-dir))
         (synctex-file (expand-file-name "main.synctex" tmp-dir))
         (lower-tex (expand-file-name "main.tex" tmp-dir))
         (upper-tex (expand-file-name "Main.tex" tmp-dir))
         (pdf-sync--synctex-input-cache nil))
    (unwind-protect
        (progn
          (write-region "%PDF-1.4\n" nil pdf-file nil 'silent)
          (write-region "% main\n" nil lower-tex nil 'silent)
          (skip-unless (and (file-exists-p upper-tex)
                            (file-equal-p lower-tex upper-tex)))
          (write-region
           "SyncTeX Version:1\nInput:1:./Main.tex\nOutput:pdf\n"
           nil synctex-file nil 'silent)
          (let ((case-fold-search nil))
            (should (equal (pdf-sync-synctex-file-name lower-tex pdf-file)
                           "./Main.tex"))))
      (delete-directory tmp-dir t))))
