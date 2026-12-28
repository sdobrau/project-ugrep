;;; project-ugrep-test.el --- Tests for project-ugrep -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'project-ugrep)

(defun project-ugrep-test--write (root relative content)
  "Write CONTENT to RELATIVE under ROOT."
  (let ((file (expand-file-name relative root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert content))))

(defun project-ugrep-test--write-gzip (root relative content)
  "Write gzip-compressed CONTENT to RELATIVE under ROOT."
  (let ((file (expand-file-name relative root))
        (default-directory root))
    (make-directory (file-name-directory file) t)
    (should
     (eq 0
         (call-process-shell-command
          (format "printf '%%s' %s | gzip > %s"
                  (shell-quote-argument content)
                  (shell-quote-argument relative))
          nil nil nil)))))

(defun project-ugrep-test--git-init (root)
  "Initialize a git repository in ROOT."
  (let ((default-directory root))
    (should (eq 0 (call-process "git" nil nil nil "init" "--quiet")))))

(defun project-ugrep-test--run-shell (root command)
  "Run shell COMMAND in ROOT and assert success."
  (let ((default-directory root))
    (should (eq 0 (call-process-shell-command command nil nil nil)))))

(defun project-ugrep-test--git-status (root)
  "Return `git status --porcelain' output for ROOT."
  (let ((default-directory root))
    (with-output-to-string
      (call-process "git" nil t nil "status" "--porcelain"))))

(defmacro project-ugrep-test--with-project (&rest body)
  "Run BODY inside a temporary git project."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "project-ugrep-test-" t)))
          (default-directory root)
          (project-list-file (expand-file-name ".projects-list" root)))
     (unwind-protect
         (progn
           (project-ugrep-test--git-init root)
           ,@body)
       (delete-directory root t))))

(defun project-ugrep-test--setup-search-project (root)
  "Create fixture files under ROOT for search tests."
  (project-ugrep-test--write root "src/a.txt"
                             "Alpha needle\nbeta\nneedle second\n")
  (project-ugrep-test--write root "ignored.txt" "needle ignored\n")
  (project-ugrep-test--write root "needle.log" "needle log\n")
  (project-ugrep-test--write root ".hidden.txt" "needle hidden\n")
  (project-ugrep-test--write root "bin.dat" "needle\0binary\n")
  (project-ugrep-test--write root ".gitignore" "ignored.txt\n*.log\n")
  (when (executable-find "gzip")
    (project-ugrep-test--write-gzip root "src/doc.txt.gz"
                                    "needle in gz\n")))

(defun project-ugrep-test--hit-keys (root xrefs)
  "Convert XREFS into sortable (FILE LINE SUMMARY) keys relative to ROOT."
  (sort
   (mapcar
    (lambda (xref)
      (let* ((location (xref-item-location xref))
             (file (xref-file-location-file location))
             (line (xref-file-location-line location))
             (summary (substring-no-properties (xref-item-summary xref))))
        (list (file-relative-name file root) line summary)))
    xrefs)
   (lambda (a b)
     (string< (format "%S" a) (format "%S" b)))))

(ert-deftest project-ugrep-test-index-command-construction ()
  (let ((project-ugrep-indexer-program "ugrep-indexer")
        (project-ugrep-indexer-args '("-I" "-z" "-X")))
    (should (equal (project-ugrep--index-command nil)
                   "ugrep-indexer -I -z -X ."))
    (should (equal (project-ugrep--index-command t)
                   "ugrep-indexer -I -z -X -f ."))))

(ert-deftest project-ugrep-test-index-sentinel-messages ()
  (let (messages)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq messages (append messages (list (apply #'format fmt args))))))
              ((symbol-function 'process-status) (lambda (_proc) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      (project-ugrep--index-sentinel 'fake-process "finished\n"))
    (should (equal messages '("project-ugrep: ugrep-indexer finished")))
    (setq messages nil)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq messages (append messages (list (apply #'format fmt args))))))
              ((symbol-function 'process-status) (lambda (_proc) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_proc) 1)))
      (project-ugrep--index-sentinel 'fake-process "exited abnormally\n"))
    (should (equal messages '("project-ugrep: ugrep-indexer failed")))))

(ert-deftest project-ugrep-test-index-and-deindex-commands ()
  (skip-unless (and (executable-find "ugrep-indexer")
                    (executable-find "ugrep")))
  (project-ugrep-test--with-project
    (project-ugrep-test--write root "src/a.txt" "needle\n")
    (let (calls)
      (cl-letf (((symbol-function 'async-shell-command)
                 (lambda (command &optional buffer &rest _)
                   (setq calls (append calls (list (list command buffer))))
                   (let ((default-directory root))
                     (call-process-shell-command command nil nil nil)))))
        (project-ugrep-index)
        (should (file-exists-p (expand-file-name "._UG#_Store" root)))
        (should (file-exists-p
                 (expand-file-name "src/._UG#_Store" root)))
        (let ((call (car (last calls))))
          (should (equal (nth 0 call) "ugrep-indexer -I -z -X ."))
          (should (equal (buffer-name (nth 1 call))
                         "*project-ugrep-index*")))

        (project-ugrep-index t)
        (should (equal (nth 0 (car (last calls)))
                       "ugrep-indexer -I -z -X -f ."))

        (project-ugrep-deindex)
        (should (equal (nth 0 (car (last calls)))
                       "ugrep-indexer -d ."))
        (should-not (file-exists-p
                     (expand-file-name "._UG#_Store" root)))
        (should-not (file-exists-p
                     (expand-file-name "src/._UG#_Store" root)))))))

(ert-deftest project-ugrep-test-indexed-search-respects-filters ()
  (skip-unless (and (executable-find "ugrep")
                    (executable-find "ugrep-indexer")))
  (project-ugrep-test--with-project
    (project-ugrep-test--setup-search-project root)
    (project-ugrep-test--run-shell
     root (project-ugrep--index-command nil))
    (let* ((case-fold-search nil)
           (hits (project-ugrep-test--hit-keys
                  root (project-ugrep--search "needle" root))))
      (should (member '("src/a.txt" 1 "Alpha needle") hits))
      (should (member '("src/a.txt" 3 "needle second") hits))
      (should-not (assoc "ignored.txt" hits))
      (should-not (assoc "needle.log" hits))
      (should-not (assoc ".hidden.txt" hits))
      (should-not (assoc "bin.dat" hits))
      (when (executable-find "gzip")
        (should (assoc "src/doc.txt.gz" hits))))))

(ert-deftest project-ugrep-test-fallback-search-without-index ()
  (skip-unless (executable-find "ugrep"))
  (project-ugrep-test--with-project
    (project-ugrep-test--setup-search-project root)
    (should-not (file-exists-p (expand-file-name "._UG#_Store" root)))
    (let* ((case-fold-search nil)
           (hits (project-ugrep-test--hit-keys
                  root (project-ugrep--search "needle" root))))
      (should (member '("src/a.txt" 1 "Alpha needle") hits))
      (should (member '("src/a.txt" 3 "needle second") hits)))))

(ert-deftest project-ugrep-test-search-sees-new-and-modified-files ()
  (skip-unless (and (executable-find "ugrep")
                    (executable-find "ugrep-indexer")))
  (project-ugrep-test--with-project
    (project-ugrep-test--setup-search-project root)
    (project-ugrep-test--run-shell
     root (project-ugrep--index-command nil))
    (project-ugrep-test--write root "src/new.txt" "new needle\n")
    (project-ugrep-test--write root "src/a.txt"
                               "Alpha needle\nbeta\nneedle second\nneedle modified\n")
    (let* ((project-ugrep-args (append project-ugrep-args '("--stats")))
           (case-fold-search nil)
           (hits (project-ugrep-test--hit-keys
                  root (project-ugrep--search "needle" root))))
      (should (member '("src/new.txt" 1 "new needle") hits))
      (should (member '("src/a.txt" 4 "needle modified") hits)))))

(ert-deftest project-ugrep-test-case-handling ()
  (skip-unless (executable-find "ugrep"))
  (project-ugrep-test--with-project
    (project-ugrep-test--write root "a.txt" "Alpha needle\n")
    (let ((case-fold-search nil))
      (should (project-ugrep--search "Alpha" root))
      (should-not (project-ugrep--search "alpha" root))
      (should-not (project-ugrep--search "ALPHA" root)))
    (let ((case-fold-search t))
      (should (project-ugrep--search "alpha" root))
      (should-not (project-ugrep--search "ALPHA" root)))))

(ert-deftest project-ugrep-test-command-entry-point ()
  (skip-unless (executable-find "ugrep"))
  (project-ugrep-test--with-project
    (project-ugrep-test--write root "a.txt" "needle\n")
    (let (shown)
      (cl-letf (((symbol-function 'xref-show-xrefs)
                 (lambda (fetcher _display)
                   (setq shown (funcall fetcher)))))
        (project-ugrep "needle")
        (should shown)
        (should (= (length shown) 1))))
    (let (shown)
      (cl-letf (((symbol-function 'xref-show-xrefs)
                 (lambda (fetcher _display)
                   (setq shown (funcall fetcher)))))
        (should-error (project-ugrep "definitely-no-match")
                      :type 'user-error)
        (should-not shown)))))

(ert-deftest project-ugrep-test-keybindings ()
  (should (eq (lookup-key project-prefix-map "u") #'project-ugrep))
  (should (eq (lookup-key project-prefix-map "i") #'project-ugrep-index))
  (should (eq (lookup-key project-prefix-map "I") #'project-ugrep-deindex))
  (should (eq (key-binding (kbd "C-x p u")) #'project-ugrep))
  (should (eq (key-binding (kbd "C-x p i")) #'project-ugrep-index))
  (should (eq (key-binding (kbd "C-x p I")) #'project-ugrep-deindex)))

(ert-deftest project-ugrep-test-index-files-are-gitignored ()
  (skip-unless (and (executable-find "ugrep-indexer")
                    (executable-find "git")))
  (project-ugrep-test--with-project
    (project-ugrep-test--write root ".gitignore" "._UG#_Store\n")
    (project-ugrep-test--write root "src/a.txt" "needle\n")
    (let ((default-directory root))
      (should (eq 0 (call-process "git" nil nil nil "config"
                                  "user.email" "test@example.com")))
      (should (eq 0 (call-process "git" nil nil nil "config"
                                  "user.name" "Test")))
      (should (eq 0 (call-process "git" nil nil nil "add" ".")))
      (should (eq 0 (call-process "git" nil nil nil "commit"
                                  "-m" "Initial"))))
    (project-ugrep-test--run-shell
     root (project-ugrep--index-command nil))
    (should (file-exists-p (expand-file-name "._UG#_Store" root)))
    (should (string= "" (project-ugrep-test--git-status root)))))

(ert-deftest project-ugrep-test-repo-gitignore-mentions-index ()
  (let* ((library (locate-library "project-ugrep"))
         (ignore-file (and library
                           (expand-file-name ".gitignore"
                                             (file-name-directory library)))))
    (should ignore-file)
    (should (file-exists-p ignore-file))
    (with-temp-buffer
      (insert-file-contents ignore-file)
      (goto-char (point-min))
      (should (re-search-forward "^\._UG#_Store$" nil t)))))

(provide 'project-ugrep-test)
;;; project-ugrep-test.el ends here
