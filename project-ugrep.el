;;; project-ugrep.el --- Project-aware ugrep search backed by ugrep-indexer -*- lexical-binding: t; -*-

;;; Commentary:
;; Provides a project-scoped regexp search command that runs
;; `ugrep --index' recursively from the project root.  Indexes are built
;; with the external `ugrep-indexer' utility and stored as hidden
;; `._UG#_Store' files in the project's directories.
;;
;; Commands:
;;   `project-ugrep'          - search the current project via xref
;;   `project-ugrep-index'    - incrementally update the project's index
;;   `project-ugrep-deindex'  - remove the project's index files
;;
;; The indexer and search flags should stay in sync: the indexer needs
;; `-I' (skip binaries), `-z' (archives/compressed files), and `-X'
;; (respect .gitignore), matching `--ignore-binary', `--decompress', and
;; `--ignore-files' in `project-ugrep-args'.

;;; Code:

(require 'project)
(require 'grep)
(require 'xref)

(declare-function project--read-regexp "project" ())
(declare-function xref--convert-hits "xref" (hits regexp))
(declare-function xref--parse-hits "xref" (grep-re line-group file-group status &optional parent-dir))
(declare-function xref--regexp-to-extended "xref" (str))
(declare-function xref--sort-hits "xref" (hits))

(defgroup project-ugrep nil
  "Project search with ugrep and its indexer."
  :group 'project)

(defcustom project-ugrep-program "ugrep"
  "Program used by `project-ugrep'."
  :type 'string
  :group 'project-ugrep)

(defcustom project-ugrep-indexer-program "ugrep-indexer"
  "Program used to build ugrep indexes for `project-ugrep'."
  :type 'string
  :group 'project-ugrep)

(defcustom project-ugrep-args
  '("--no-config"
    "--index"
    "--null"
    "-nH"
    "-s"
    "-E"
    "-I"
    "--ignore-files"
    "--decompress"
    "--no-heading"
    "--color=never")
  "Extra arguments passed to `project-ugrep-program'.
The Emacs regexp is converted to an extended regexp and passed via
`-e', and the project root is searched recursively."
  :type '(repeat string))

(defcustom project-ugrep-indexer-args
  '("-I" "-z" "-X")
  "Arguments passed to `project-ugrep-indexer-program'.
These should match the file-filtering options in `project-ugrep-args'."
  :type '(repeat string)
  :group 'project-ugrep)

(defun project-ugrep--root ()
  "Return the current project root as a directory name.
Prompt for a project if necessary."
  (let* ((pr (project-current t))
         (root (expand-file-name (project-root pr))))
    (file-name-as-directory root)))

(defun project-ugrep--index-command (force)
  "Return the shell command used to index the current project.
When FORCE is non-nil, pass `-f' to reindex all files."
  (let ((args (append (list project-ugrep-indexer-program)
                      project-ugrep-indexer-args
                      (when force '("-f"))
                      (list "."))))
    (mapconcat #'shell-quote-argument args " ")))

(defun project-ugrep--index-sentinel (process _event)
  "Report completion of an index PROCESS via `message'."
  (when (memq (process-status process) '(exit signal))
    (if (and (eq (process-status process) 'exit)
             (zerop (process-exit-status process)))
        (message "project-ugrep: ugrep-indexer finished")
      (message "project-ugrep: ugrep-indexer failed"))))

(defun project-ugrep--search (regexp root)
  "Search ROOT for REGEXP with ugrep and return a list of xrefs."
  (let* ((default-directory root)
         (args (append project-ugrep-args
                       (when (and case-fold-search
                                  (isearch-no-upper-case-p regexp t))
                         '("-i"))
                       (list "-e" (xref--regexp-to-extended regexp) ".")))
         (buf (get-buffer-create " *project ugrep output*"))
         (status nil)
         (hits nil))
    (pcase-let ((`(,grep-re ,file-group ,line-group . ,_)
                 (car grep-regexp-alist)))
      (with-current-buffer buf
        (setq default-directory root)
        (erase-buffer)
        (setq status (apply #'process-file project-ugrep-program
                            nil buf nil args))
        (setq hits (xref--parse-hits grep-re line-group file-group status))))
    (xref--convert-hits (xref--sort-hits hits) regexp)))

;;;###autoload
(defun project-ugrep (regexp)
  "Search the current project for REGEXP with `ugrep --index'.
The search is recursive from the project root and results are shown as
xrefs (using `xref-show-xrefs-function', e.g. `consult-xref')."
  (interactive (list (project--read-regexp)))
  (let* ((root (project-ugrep--root))
         (xrefs (project-ugrep--search regexp root)))
    (if xrefs
        (xref-show-xrefs (lambda () xrefs) nil)
      (user-error "No matches for: %s" regexp))))

;;;###autoload
(defun project-ugrep-index (&optional force)
  "Update the ugrep index of the current project.
The `ugrep-indexer' utility indexes incrementally by default.  With a
prefix argument FORCE, reindex all files."
  (interactive "P")
  (let* ((root (project-ugrep--root))
         (default-directory root)
         (cmd (project-ugrep--index-command force))
         (buf (get-buffer-create "*project-ugrep-index*")))
    (async-shell-command cmd buf)
    (let ((proc (get-buffer-process buf)))
      (when proc
        (set-process-sentinel proc #'project-ugrep--index-sentinel)))))

;;;###autoload
(defun project-ugrep-deindex ()
  "Delete the ugrep index files of the current project."
  (interactive)
  (let* ((root (project-ugrep--root))
         (default-directory root)
         (cmd (mapconcat #'shell-quote-argument
                         (list project-ugrep-indexer-program "-d" ".")
                         " "))
         (buf (get-buffer-create "*project-ugrep-index*")))
    (async-shell-command cmd buf)
    (let ((proc (get-buffer-process buf)))
      (when proc
        (set-process-sentinel proc #'project-ugrep--index-sentinel)))))

(define-key project-prefix-map "u" #'project-ugrep)
(define-key project-prefix-map "i" #'project-ugrep-index)
(define-key project-prefix-map "I" #'project-ugrep-deindex)

(provide 'project-ugrep)
;;; project-ugrep.el ends here
