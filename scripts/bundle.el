;;; bundle.el --- Bundle lib/ into a single l-built.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Concatenates every module under `lib/' into a single `l-built.el' at
;; the repo root.  The bundle is what ships to Cask/package.el consumers:
;; `package-build''s default file spec only picks up `*.el' at the repo
;; root, which drops `lib/*.el' from the installed package.  Committing
;; the pre-built bundle sidesteps that without moving the source layout.
;;
;; What this script does
;; ---------------------
;;
;; 1. Loads the runtime (`l-main', `l-syntax', ...) so the l-syntax
;;    reader (`l--make-syntax-reader') and `ldef' macros are available
;;    during bundling.
;; 2. Iterates the module list in dependency order.  For each file:
;;    - Reads top-level forms with the standard reader, unless the file
;;      declares `-*- l-syntax: t -*-' in its prop-line, in which case
;;      forms are read through the syntax-aware reader so the resulting
;;      bundle contains fully-expanded standard elisp (the bundle itself
;;      is not an l-syntax file).
;;    - Drops inter-module `(require 'l-...)' calls (the required module
;;      is already inlined above) and per-file `(provide '...)' /
;;      `l-require' calls (re-emitted at the bottom).
;;    - Emits a `;; ---- MODULE: <name> ----' banner then the surviving
;;      forms via `prin1'.
;; 3. Emits a footer with `(provide 'l-<module>)' for every module and
;;    finally `(provide 'l-built)'.
;;
;; Usage
;; -----
;;
;;     make bundle       ; regenerate l-built.el
;;     make bundle-check ; regenerate and fail if the working tree drifts
;;
;; `scripts/release.el' calls `l-bundle' during release so the tagged
;; commit always contains a fresh `l-built.el'.

;;; Code:

(require 'subr-x)
(require 'cl-lib)

;; No runtime load needed: the bundler reads forms textually and only
;; applies the l-syntax `@doc' grouping (a purely syntactic pass) —
;; macro expansion happens at load time in the consumer's Emacs.

(defconst l-bundle--root
  (expand-file-name ".." (file-name-directory
                          (or load-file-name buffer-file-name)))
  "Repo root, captured at load time so `--funcall l-bundle' works.")

(defconst l-bundle--modules
  '(("lib/core/l-exception.el"                . l-exception)
    ("lib/core/l-generic-state.el"            . l-generic-state)
    ("lib/core/l-generic-type-predicates.el"  . l-generic-type-predicates)
    ("lib/core/l-generic.el"                  . l-generic)
    ("lib/core/l-main.el"                     . l-main)
    ("lib/l-mode/l-mode.el"                   . l-mode)
    ("lib/core/l-syntax.el"                   . l-syntax)
    ("lib/utilities/l-function.el"            . l-function)
    ("lib/utilities/l-typeclasses/algebra.el" . algebra)
    ("lib/utilities/l-typeclasses.el"         . l-typeclasses))
  "Ordered (RELATIVE-PATH . FEATURE) pairs for the bundle.
Order is topological with respect to the internal require graph.")

(defun l-bundle--file-wants-l-syntax-p (path)
  "Return non-nil if PATH's prop-line declares `l-syntax: t'."
  (with-temp-buffer
    (insert-file-contents path nil 0 1024)
    (goto-char (point-min))
    (looking-at "^.*-\\*-.*l-syntax:[ \t]*t.*-\\*-")))

(defun l-bundle--internal-feature-p (sym)
  "Return non-nil if SYM names a bundled module."
  (memq sym (mapcar #'cdr l-bundle--modules)))

(defun l-bundle--drop-form-p (form)
  "Return non-nil if FORM should be omitted from the bundle.
Drops `(require 'INTERNAL)', `(provide 'INTERNAL)', and
`(l-require 'INTERNAL)' — all handled by the bundle itself."
  (and (consp form)
       (memq (car form) '(require provide l-require))
       (consp (cdr form))
       (let ((arg (cadr form)))
         (and (consp arg)
              (eq (car arg) 'quote)
              (symbolp (cadr arg))
              (or (l-bundle--internal-feature-p (cadr arg))
                  ;; `algebra' is only referenced from l-typeclasses via
                  ;; `l-require'; keep the drop generic.
                  (eq (cadr arg) 'algebra))))))

(defun l-bundle--doc-grouping-reader (stream)
  "Read one form from STREAM and group `@doc DOCSTRING FORM' triples.
Mirrors the grouping half of `l--make-syntax-reader' without applying
`macroexpand-all' — the bundle stores unexpanded forms so macros
expand normally at load time in the consumer's Emacs."
  (let ((form (read stream)))
    (if (eq form '@doc)
        (condition-case nil
            (let* ((docstring (read stream))
                   (next-form (read stream)))
              (list '@doc docstring next-form))
          (end-of-file form))
      form)))

(defun l-bundle--read-forms (path)
  "Read every top-level form from PATH.
For files that declare `l-syntax: t' in their prop-line, groups
`@doc DOCSTRING FORM' triples so the docstring stays attached to the
following form after the bundle is loaded without the l-syntax reader."
  (with-temp-buffer
    (insert-file-contents path)
    (goto-char (point-min))
    (let* ((l-syntax-file-p (l-bundle--file-wants-l-syntax-p path))
           (reader (if l-syntax-file-p
                       #'l-bundle--doc-grouping-reader
                     #'read))
           (forms '()))
      (condition-case nil
          (while t
            (push (funcall reader (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun l-bundle--serialize-form (form)
  "Return FORM printed with maximum readability for the bundle."
  (let ((print-level nil)
        (print-length nil)
        (print-quoted t)
        (print-escape-newlines nil)
        (print-circle nil))
    (prin1-to-string form)))

(defun l-bundle--module-block (rel feature)
  "Return the bundled text for module REL / FEATURE."
  (let* ((path (expand-file-name rel l-bundle--root))
         (forms (cl-remove-if #'l-bundle--drop-form-p
                              (l-bundle--read-forms path))))
    (concat
     (format "\n;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;\n")
     (format ";;; MODULE: %s (from %s)\n" feature rel)
     (format ";;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;\n\n")
     (mapconcat #'l-bundle--serialize-form forms "\n")
     "\n")))

(defun l-bundle--header ()
  "Return the bundle preamble."
  (concat
   ";;; l-built.el --- Bundled build of l.el modules -*- lexical-binding: t; -*-\n"
   ";;\n"
   ";; This file is GENERATED by scripts/bundle.el.  Do not edit by hand.\n"
   ";; Regenerate with `make bundle'.  The source of truth lives in `lib/'.\n"
   ";;\n"
   ";; The bundle exists so Cask/package.el consumers get a working install:\n"
   ";; `package-build''s default file spec only copies `*.el' at the repo root,\n"
   ";; which drops everything under `lib/'.  Shipping a pre-built single file\n"
   ";; sidesteps that without flattening the source layout.\n\n"
   ";;; Code:\n"
   "(require 'cl-lib)\n"
   "(require 'eieio)\n"
   "(require 'seq)\n"))

(defun l-bundle--footer ()
  "Return the bundle postamble: provides for every module + `l-built'."
  (concat
   "\n\n"
   ";;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;\n"
   ";;; Provides\n"
   ";;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;\n\n"
   (mapconcat (lambda (cell) (format "(provide '%s)" (cdr cell)))
              l-bundle--modules
              "\n")
   "\n(provide 'l-built)\n"
   ";;; l-built.el ends here\n"))

(defun l-bundle ()
  "Regenerate `l-built.el' at the repo root from `lib/**/*.el'."
  (let* ((root l-bundle--root)
         (out (expand-file-name "l-built.el" root))
         (body (mapconcat (lambda (cell)
                            (l-bundle--module-block (car cell) (cdr cell)))
                          l-bundle--modules
                          "")))
    (with-temp-file out
      (insert (l-bundle--header))
      (insert body)
      (insert (l-bundle--footer)))
    (message "Wrote %s" out)))

(provide 'bundle)
;;; bundle.el ends here
