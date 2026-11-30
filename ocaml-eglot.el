;;; ocaml-eglot.el --- An OCaml companion for Eglot   -*- coding: utf-8; lexical-binding: t -*-

;; Copyright (C) 2024-2026  The OCaml-eglot Project Contributors
;; Licensed under the MIT license.

;; Author: Xavier Van de Woestyne <xaviervdw@gmail.com>
;;         Frédéric Bour
;;         Simon Castellan
;;         Thomas Refis
;;         Ulysse Gerard
;; Maintainer: Xavier Van de Woestyne <xaviervdw@gmail.com>
;; Created: 20 September 2024
;; Keywords: ocaml languages
;; URL: https://github.com/tarides/ocaml-eglot
;; Package-Requires: ((emacs "29.1"))
;; Package-Version: 1.3.0
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provides a development environment for writing OCaml code.  Built on
;; top of `ocaml-lsp-server`
;; (https://ocaml.org/p/ocaml-lsp-server/latest) via Eglot
;; (https://www.gnu.org/software/emacs/manual/html_mono/eglot.html)
;; for LSP interactions.  `ocaml-eglot` provides standard
;; implementations of the various custom-requests exposed by
;; `ocaml-lsp-server`.

;; Under the bonnet, `ocaml-eglot` and `ocaml-lsp-server` take
;; advantage of `merlin` (https://ocaml.org/p/merlin-lib/latest) as a
;; library to provide advanced IDE services.

;;; Code:

(require 'flymake)
(require 'flycheck nil 'noerror)
(require 'xref)
(require 'cl-lib)
(require 'ocaml-eglot-util)
(require 'ocaml-eglot-req)
(require 'ocaml-eglot-type-enclosing)
(require 'ocaml-eglot-xref)
(require 'ocaml-eglot-completion)
(require 'eglot)

(declare-function flycheck-next-error "ext:flycheck")
(declare-function flycheck-previous-error "ext:flycheck")

(defgroup ocaml-eglot nil
  "All interactions from Eglot to OCaml-lsp-server."
  :link '(url-link "https://ocaml.org")
  :group 'languages
  :prefix "ocaml-eglot-")

;;; Customizable variables

(defcustom ocaml-eglot-type-search-limit 20
  "The limit of number of search result for type and polarity search."
  :group 'ocaml-eglot
  :type 'natnum)

(defcustom ocaml-eglot-type-search-include-doc t
  "Include documentation in type search result."
  :group 'ocaml-eglot
  :type 'boolean)

(defcustom ocaml-eglot-construct-with-local-values nil
  "If non-nil, `ocaml-eglot-construct' includes values in the local environment.
Otherwise, `ocaml-eglot-construct' only includes constructors."
  :group 'ocaml-eglot
  :type 'boolean)

(defcustom ocaml-eglot-preferred-markupkind "markdown"
  "Preferred markup format."
  :group 'ocaml-eglot
  :type 'string)

(defcustom ocaml-eglot-open-window-strategy 'smart
  "Defines window opening strategy."
  :group 'ocaml-eglot
  :type '(choice (const :tag "Open a new window only if the target differs" smart)
                 (const :tag "Always open in a new window" new)
                 (const :tag "Always open in the current window" current)))

(defcustom ocaml-eglot-syntax-checker 'flymake
  "Defines the syntax checker to use."
  :group 'ocaml-eglot
  :type `(choice
          (const :tag "Use Flymake" flymake)
          ,@(when (and (featurep 'flycheck)
                       (featurep 'flycheck-eglot))
              '((const :tag "Use Flycheck" flycheck)))))

(defcustom ocaml-eglot-use-completion-at-point nil
  "If non-nil, use `ocaml-eglot-completion-at-point' for completion.
This replaces Eglot's default completion in buffers where
`ocaml-eglot-mode' is enabled.  It takes effect when Eglot starts
managing a buffer, so set it before visiting any OCaml files."
  :group 'ocaml-eglot
  :type 'boolean)

(defcustom ocaml-eglot-docs-buffer-name "*ocaml-eglot-docs*"
  "The name of the buffer showing documentation."
  :group 'ocaml-eglot
  :type 'string)

;;; Faces

(defface ocaml-eglot-value-name-face
  '((t :inherit font-lock-function-name-face))
  "Face describing the names of values (used for search for example)."
  :group 'ocaml-eglot)

(defface ocaml-eglot-value-type-face
  '((t :inherit font-lock-doc-face))
  "Face describing the types of values (used for search for example)."
  :group 'ocaml-eglot)

(defface ocaml-eglot-value-doc-face
  '((t :inherit font-lock-comment-face))
  "Face describing the doc of values (used for search for example)."
  :group 'ocaml-eglot)

(defface ocaml-eglot-highlight-region-face
  '((t (:inherit highlight)))
  "Face used when highlighting a region."
  :group 'ocaml-eglot)

;; Custom extension

(defcustom ocaml-eglot-client-capabilities
  (list "jumpToNextHole")
  "List of custom client commands."
  :type '(set (const "jumpToNextHole"))
  :group 'ocaml-eglot)

;;; Features

;; Jump to errors

(defun ocaml-eglot--invalid-syntax-checker ()
  "Error when trying to trigger an invalid syntax checker."
  (error "Unknown syntax checker: %s" ocaml-eglot-syntax-checker))

(defun ocaml-eglot-error-next ()
  "Jump to the next error."
  (interactive)
  (pcase ocaml-eglot-syntax-checker
    ('flymake (call-interactively #'flymake-goto-next-error))
    ('flycheck (call-interactively #'flycheck-next-error))
    (_ (ocaml-eglot--invalid-syntax-checker))))

(defun ocaml-eglot-error-prev ()
  "Jump to the previous error."
  (interactive)
  (pcase ocaml-eglot-syntax-checker
    ('flymake (call-interactively #'flymake-goto-prev-error))
    ('flycheck (call-interactively #'flycheck-previous-error))
    (_ (ocaml-eglot--invalid-syntax-checker))))

;; Jump to definition
;; The following commands are based primarily on `xref' and are
;; here in correspondence with the `merlin` mode.

(defalias 'ocaml-eglot-locate #'xref-find-definitions)
(defalias 'ocaml-eglot-find-definition #'xref-find-definitions)

(defun ocaml-eglot-find-declaration ()
  "Find the declaration of identifier at point."
  (interactive)
  (let ((ocaml-eglot-locate-preference 'mli)
        (xref-prompt-for-identifier nil))
    (call-interactively #'xref-find-definitions)))

(defun ocaml-eglot-find-identifier-definition ()
  "Find the definition of identifier at point."
  (interactive)
  (let ((ocaml-eglot-locate-preference 'ml)
        (xref-prompt-for-identifier t))
    (call-interactively #'xref-find-definitions)))

(defun ocaml-eglot-find-identifier-declaration ()
  "Find the declaration of identifier at point."
  (interactive)
  (let ((ocaml-eglot-locate-preference 'mli)
        (xref-prompt-for-identifier t))
    (call-interactively #'xref-find-definitions)))

;; Jump type declaration of expression

(defun ocaml-eglot--find-type-definition (strategy)
  "Find the definition of the type of the expression at point using STRATEGY."
  (let* ((query-result (ocaml-eglot-req--type-definition))
         (result (ocaml-eglot-util--vec-first-or-nil query-result)))
    (if result
        (let* ((uri (cl-getf result :uri))
               (range (cl-getf result :range))
               (file (ocaml-eglot-util--uri-to-path uri)))
          (ocaml-eglot-util--visit-file strategy (buffer-file-name) file range))
      (eglot--error "Not in environment"))))

(defun ocaml-eglot-find-type-definition ()
  "Find the definition of the type of the expression at point."
  (interactive)
  (ocaml-eglot--find-type-definition 'current))

(defun ocaml-eglot-find-type-definition-in-new-window ()
  "Find the definition of the type of the expression at point.
Show it in a new window."
  (interactive)
  (ocaml-eglot--find-type-definition 'new))

(defun ocaml-eglot-find-type-definition-in-current-window ()
  "Find the definition of the type of the expression at point.
Show it in the current window."
  (interactive)
  (ocaml-eglot--find-type-definition 'current))

;; Infer interface

(defun ocaml-eglot--find-alternate-file (uri)
  "Return the alternative file for a given URI."
  (let ((uris (ocaml-eglot-req--switch-file uri)))
    (ocaml-eglot-util--vec-first-or-nil uris)))

(defun ocaml-eglot-infer-interface (&optional need-confirmation)
  "Infer the interface for the current file.
If NEED-CONFIRMATION is set to non-nil, it will prompt a confirmation."
  (interactive)
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleInferIntf)
  (ocaml-eglot-util--ensure-interface)
  (let* ((current-uri (ocaml-eglot-util--current-uri))
         (impl-uri (ocaml-eglot--find-alternate-file current-uri)))
    (if (ocaml-eglot-util--load-uri impl-uri)
        (when (or (not need-confirmation)
                  (y-or-n-p "Try to generate interface? ") )
          (let ((result (ocaml-eglot-req--infer-intf impl-uri)))
            (when (or (= (buffer-size) 0)
                      (y-or-n-p "The buffer is not empty, overwrite it? "))
              (erase-buffer)
              (insert result))))
      (when (not need-confirmation)
        (eglot--error "%s is not loaded" impl-uri)))))

;; Find alternate file `ml<->mli'

(defun ocaml-eglot-alternate-file (&optional in-other-window)
  "Visit the alternative file (ml to mli and vice versa).

If optional IN-OTHER-WINDOW is non-nil, find the file in another window."
  (interactive "P")
  ;; We don't rely on `tuareg-find-alternate-file‘ because the
  ;; interface generation relies on `ocamlmerlin’.
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleSwitchImplIntf)
  (when-let* ((current-uri (ocaml-eglot-util--current-uri))
              (uri (ocaml-eglot--find-alternate-file current-uri))
              (file (ocaml-eglot-util--uri-to-path uri)))
    (if in-other-window
        (find-file-other-window file)
      (find-file file))))

(defun ocaml-eglot-find-identifier-in-alternate-file (&optional in-other-window)
  "Find the declaration of the identifier at point in the alternative file.

If optional IN-OTHER-WINDOW is non-nil, find the declaration in another window."
  (interactive "P")
  (let* ((identifier (xref-backend-identifier-at-point (xref-find-backend)))
         (identifier-str (substring-no-properties identifier))
         (alternate-buffer
          (progn
            (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleSwitchImplIntf)
            (when-let* ((current-uri (ocaml-eglot-util--current-uri))
                        (uri (ocaml-eglot--find-alternate-file current-uri))
                        (file (ocaml-eglot-util--uri-to-path uri)))
              (or (get-file-buffer file) (find-file-noselect file))))))
    (xref-push-marker-stack)
    ;; Find, or create, the buffer for the alternate file.
    (condition-case error
        (with-current-buffer alternate-buffer
          ;; We go to the end of buffer to work around https://github.com/ocaml/ocaml-lsp/issues/1586
          (goto-char (point-max))
          (if in-other-window
              (xref-find-definitions-other-window identifier-str)
            (xref-find-definitions identifier-str))
          ;; Restore `xref--history'. `xref-find-definitions' will put
          ;; a marker at the end of the alternate file, but we want to
          ;; jump back to the non-alternative file rather.
          (setq xref--history `(,(cdr (car xref--history)) . ,(cdr xref--history))))
      (user-error
       ;; For some reason the LSP sometimes fails find the
       ;; definition/declaration of values. Type
       ;; declaration/definitions do not seem suffer from this issue.
       ;; When this happens, `xref-find-definitions' throws an
       ;; `user-error' that we catch here.
       (user-error "Couldn't find %s in `%s', error message from LSP: %s" identifier (buffer-name alternate-buffer) (cadr error))))))

;; Hook when visiting new interface file

(defun ocaml-eglot--file-hook ()
  "Hook to try to generate interface on visiting new files."
  (when (and
         (ocaml-eglot-util--on-interface)
         (= (buffer-size) 0))
    (ocaml-eglot-infer-interface t )))

;; Holes

(defun ocaml-eglot--first-hole-aux (holes pos comparison)
  "Return the first hole of the list HOLES since a POS using COMPARISON."
  (when (and holes (not (equal [] holes)))
    (let* ((hd (car holes))
           (tl (cdr holes))
           (h-start (cl-getf hd :start))
           (cmp (ocaml-eglot-util--compare-position h-start pos)))
      (if (funcall comparison cmp 0) hd
        (ocaml-eglot--first-hole-aux tl pos comparison)))))

(defun ocaml-eglot--first-hole-at (holes pos comparison)
  "Return the first hole of the list HOLES since a POS using COMPARISON.
If there is no available holes, it returns the first one of HOLES."
  (let ((hole (ocaml-eglot--first-hole-aux holes pos comparison)))
    (if hole hole (car holes))))

(defun ocaml-eglot--get-first-hole-in (start end)
  "Return the first hole in a given range denoted by START and END."
  (if (ocaml-eglot-req--server-capable :experimental :ocamllsp :handleJumpToTypedHole)
      (let ((range `(:start ,start :end ,end)))
        (ocaml-eglot-req--hole start 'next range))
    (let* ((holes (ocaml-eglot-req--holes))
           (hole (ocaml-eglot--first-hole-at holes start '>=)))
      (when hole
        (let ((hole-start (cl-getf hole :start))
              (hole-end (cl-getf hole :end)))
          (when (and (>= (ocaml-eglot-util--compare-position hole-start start) 0)
                     (<= (ocaml-eglot-util--compare-position hole-end end) 0))
            hole))))))

(defun ocaml-eglot--first-hole-in (start end)
  "Jump to the first hole in a given range denoted by START and END."
  (when-let* ((hole (ocaml-eglot--get-first-hole-in start end))
              (hole-start (cl-getf hole :start)))
    (ocaml-eglot-util--jump-to hole-start)))

(defun ocaml-eglot--hole-prev ()
  "Jump to the previous hole."
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleTypedHoles)
  (let* ((current-pos (eglot--pos-to-lsp-position))
         (holes (reverse (ocaml-eglot-req--holes)))
         (hole (ocaml-eglot--first-hole-at holes current-pos '<)))
    (when hole (ocaml-eglot-util--jump-to-range hole))))

(defun ocaml-eglot--hole-next ()
  "Jump to the next hole."
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleTypedHoles)
  (let* ((current-pos (eglot--pos-to-lsp-position))
         (holes (ocaml-eglot-req--holes))
         (hole (ocaml-eglot--first-hole-at holes current-pos '>)))
    (when hole (ocaml-eglot-util--jump-to-range hole))))

(defun ocaml-eglot--hole-jump (direction)
  "Jump to the following hole (by DIRECTION)."
  (if (ocaml-eglot-req--server-capable :experimental :ocamllsp :handleJumpToTypedHole)
      (let* ((current-pos (eglot--pos-to-lsp-position))
             (range (ocaml-eglot-util--current-range-or-nil))
             (hole (ocaml-eglot-req--hole current-pos direction range)))
        (when hole (ocaml-eglot-util--jump-to-range hole)))
    (pcase direction
      ('prev (ocaml-eglot--hole-prev))
      (_ (ocaml-eglot--hole-next)))))

(defun ocaml-eglot-hole-prev ()
  "Jump to the previous hole."
  (interactive)
  (ocaml-eglot--hole-jump 'prev))

(defun ocaml-eglot-hole-next ()
  "Jump to the next hole."
  (interactive)
  (ocaml-eglot--hole-jump 'next))

;; Jump to source elements

(defun ocaml-eglot-jump ()
  "Jump to the closest fun/let/match/module/module-type/match-case."
  (interactive)
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleJump)
  (let ((jumps-result (cl-getf (ocaml-eglot-req--jump) :jumps)))
    (when (<= (length jumps-result) 0)
      (eglot--error "No matching target"))
    (let* ((jumps
            (mapcar
             (lambda (jump)
               (let ((key (cl-getf jump :target))
                     (value (cl-getf jump :position)))
                 (cons key value)))
             jumps-result))
           (selected (completing-read "Target: " jumps))
           (position (alist-get selected jumps nil nil #'string-equal)))
      (if position
          (ocaml-eglot-util--jump-to position)
        (eglot--error "Target not found")))))

(defun ocaml-eglot--phrase (direction)
  "Move to the next or previous phrase using DIRECTION."
  (if (ocaml-eglot-req--server-capable :experimental :ocamllsp :handlePhrase)
      (let ((result (ocaml-eglot-req--phrase direction)))
        (when result
          (ocaml-eglot-util--jump-to result)))
    (let* ((result (ocaml-eglot-req--phrase-legacy direction))
           (json-result (ocaml-eglot-util--merlin-call-result result))
           (pos (cl-getf json-result :pos)))
      (when pos
        (let ((target (ocaml-eglot-util--pos-to-point pos)))
          (ocaml-eglot-util--goto-char target))))))

(defun ocaml-eglot-phrase-next ()
  "Go to the beginning of the next phrase."
  (interactive)
  (ocaml-eglot--phrase "next"))

(defun ocaml-eglot-phrase-prev ()
  "Go to the beginning of the previous phrase."
  (interactive)
  (ocaml-eglot--phrase "prev"))

;; Search by type or polarity

(defun ocaml-eglot--search-as-key (value-name value-type value-doc)
  "Format a search entry given a VALUE-NAME, a VALUE-TYPE and a VALUE-DOC."
  (let ((name (propertize value-name 'face 'ocaml-eglot-value-name-face))
        (type (propertize value-type 'face 'ocaml-eglot-value-type-face))
        (doc (propertize value-doc 'face 'ocaml-eglot-value-doc-face)))
    (concat name " : " type " " doc)))

(defun ocaml-eglot--search-as-doc (docstring)
  "If the documentation (using DOCSTRING) is present, keep only the first line."
  (let* ((doc (or (and docstring (cl-getf docstring :value)) ""))
         (line (split-string doc "[\r\n]+")))
    (car line)))

(defun ocaml-eglot--search-to-completion (entries key-completable)
  "Transforms a list of ENTRIES into a search candidate (autocomplete).
KEY-COMPLETABLE define the current value to be selected."
  (mapcar
   (lambda (entry)
     (let* ((value-name (cl-getf entry :name))
            (value-type (cl-getf entry :typ))
            (value-hole (cl-getf entry key-completable))
            (value-doc (ocaml-eglot--search-as-doc (cl-getf entry :doc)))
            (key (ocaml-eglot--search-as-key value-name value-type value-doc)))
       (cons key value-hole)))
   entries))

(defun ocaml-eglot--search-completion (choices selected)
  "Hook completion (SELECTED) for keeping CHOICES ordered by score."
  (alist-get selected choices nil nil #'equal))

(defun ocaml-eglot--search-complete-sort (choices)
  "Keep returned search entries (CHOICES) ordered by score."
  (lambda (string pred action)
    (if (eq action 'metadata)
	'(metadata (display-sort-function . identity)
		   (cycle-sort-function . identity))
      (complete-with-action action choices string pred))))

(defun ocaml-eglot--search (query limit key)
  "Search for a value by its type or polarity using QUERY.
The universal prefix argument can be used to change the maximum number
of results (LIMIT).  KEY defines the current value to be selected."
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleTypeSearch)
  (let* ((limit (or (if (> limit 1) limit nil)
                    ocaml-eglot-type-search-limit))
         (with-doc (or ocaml-eglot-type-search-include-doc :json-false))
         ;; We use plaintext because the result of the documentation may
         ;; be truncated
         (entries (ocaml-eglot-req--search query limit with-doc "plaintext"))
         (choices (ocaml-eglot--search-to-completion entries key))
         (chosen  (ocaml-eglot--search-completion
                   choices
                   (completing-read
                    "Candidates: "
                    (ocaml-eglot--search-complete-sort choices)
                    nil nil nil t))))
    chosen))

(defun ocaml-eglot-search (query &optional limit)
  "Search for a value by its type or polarity using QUERY.
The universal prefix argument can be used to change the maximum number
of results (LIMIT)."
  (interactive "sSearch query: \np")
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleTypeSearch)
  (let* ((start (eglot--pos-to-lsp-position))
         (chosen (ocaml-eglot--search query limit :constructible))
         (result (concat "(" chosen ")"))
         (end (ocaml-eglot-util--position-increase-char start result)))
    (when (region-active-p)
      (delete-region (region-beginning) (region-end)))
    (insert result)
    (ocaml-eglot--first-hole-in start end)))

(defun ocaml-eglot--search-def-or-decl (callback query &optional limit)
  "Search for a definition or declaration using QUERY (type or polarity).
The universal prefix argument can be used to change the maximum number
of results (LIMIT).  CALLBACK is used to define the jump strategy."
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleTypeSearch)
  (let ((result (ocaml-eglot--search query limit :name)))
    (funcall callback result)))

(defun ocaml-eglot-search-definition (query &optional limit)
  "Search for a definition using QUERY (type or polarity).
The universal prefix argument can be used to change the maximum number
of results (LIMIT)."
  (interactive "sSearch query: \np")
  (ocaml-eglot--search-def-or-decl
   (lambda (identifier)
     (let ((ocaml-eglot-locate-preference 'ml))
       (xref-find-definitions identifier)))
   query
   limit))

(defun ocaml-eglot-search-declaration (query &optional limit)
  "Search for a declaration using QUERY (type or polarity).
The universal prefix argument can be used to change the maximum number
of results (LIMIT)."
  (interactive "sSearch query: \np")
  (ocaml-eglot--search-def-or-decl
   (lambda (identifier)
     (let ((ocaml-eglot-locate-preference 'mli))
       (xref-find-definitions identifier)))
   query
   limit))

;; Construct

(defun ocaml-eglot--construct-local-values (with-local-value)
  "Constructs WITH-LOCAL-VALUE parameter for the `construct’ query."
  (if (or with-local-value ocaml-eglot-construct-with-local-values)
      "local"
    "none"))

(defun ocaml-eglot-construct (&optional arg)
  "Construct over the current hole.
Use ARG to include local values."
  (interactive "P")
  (ocaml-eglot-req--server-capable-or-lose :experimental :ocamllsp :handleConstruct)
  (let* (
        ; When region is not active, we extend the current pos by one char
        ; before and after to be sure to capture the hole at point if the
        ; cursor is right before, or right after.
         (current-range (ocaml-eglot-util--current-range-or-adjust 1 1))
         (start (cl-getf current-range :start))
         (end (cl-getf current-range :end))
         (hole (ocaml-eglot--get-first-hole-in start end)))
    (if (not hole)
        (eglot--error "Not a hole")
      (let* ((with-local-value (ocaml-eglot--construct-local-values arg))
             (hole-start (cl-getf hole :start))
             (result (ocaml-eglot-req--construct hole-start 1 with-local-value))
             (range (cl-getf result :position))
             (suggestions (append (cl-getf result :result) nil)))
        (when (equal suggestions [])
          (eglot--error "No constructors for this hole"))
        (cl-labels
            ((insert-construct-choice (subst)
               (let* ((start (cl-getf range :start))
                      (end (ocaml-eglot-util--position-increase-char
                            start subst)))
                 (ocaml-eglot-util--replace-region range subst)
                 (ocaml-eglot--first-hole-in start end))))
          (if (= (length suggestions) 1)
              (insert-construct-choice (car suggestions))
            (let ((choice (completing-read "Constructor: " suggestions nil t)))
              (insert-construct-choice choice))))))))

;; Get Documentation

(defun ocaml-eglot--display-documentation (doc)
  "Display DOC, the formatted documentation of an identifier.
Short documentation is displayed in the echo area.  Longer documentation
is displayed in the buffer named by `ocaml-eglot-docs-buffer-name'."
  (if (let ((width (window-max-chars-per-line (minibuffer-window))))
        ;; Count lines as they will be displayed in the echo area, not
        ;; by newlines, because formatting Markdown joins each
        ;; paragraph into a single long line.
        (<= (cl-loop for line in (split-string doc "\n")
                     sum (max 1 (ceiling (string-width line) width)))
            8))
      (message "%s" doc)
    (let ((curr-dir default-directory))
      (with-current-buffer (get-buffer-create ocaml-eglot-docs-buffer-name)
        ;; DOC is already fontified, so use a major mode which will
        ;; not refontify it.
        (unless (eq major-mode 'special-mode)
          (special-mode))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert doc))
        (goto-char (point-min))
        (use-local-map ocaml-eglot-type-enclosing-buffer-map)
        (setq default-directory curr-dir)))
    (display-buffer ocaml-eglot-docs-buffer-name)))

(defun ocaml-eglot--document-aux (identifier)
  "Displays the OCaml documentation for the IDENTIFIER under the cursor."
  (if-let* ((result (ocaml-eglot-req--get-documentation
                     identifier ocaml-eglot-preferred-markupkind))
            (doc-value (cl-getf result :doc)))
      (ocaml-eglot--display-documentation
       (ocaml-eglot-util--format-markup doc-value))
    (message "No documentation available")))

(defun ocaml-eglot-document ()
  "Displays the OCaml documentation for the identifier under the cursor."
  (interactive)
  (ocaml-eglot--document-aux nil))

(defun ocaml-eglot-document-identifier (identifier)
  "Displays the OCaml documentation for a given IDENTIFIER."
  (interactive "sIdentifier: ")
  (ocaml-eglot--document-aux identifier))

;; Type Enclosings

(defun ocaml-eglot-type-expression (expression)
  "Prompt the user for expression EXPRESSION and print its type."
  (interactive "sExpression: ")
  (if (ocaml-eglot-req--server-capable
       :experimental :ocamllsp :handleTypeExpression)
      (let ((type-expr (ocaml-eglot-req--type-expression expression)))
        (ocaml-eglot-type-enclosing--display type-expr nil))
    (let* ((result (ocaml-eglot-req--type-expression-legacy expression))
           (type-expr (ocaml-eglot-util--merlin-call-result result)))
      (ocaml-eglot-type-enclosing--display type-expr nil))))

(defun ocaml-eglot-type-enclosing (&optional prefix)
  "Print the type of the expression under point (or of the region, if it exists).
If called repeatedly, increase the verbosity of the type shown.
if PREFIX is given, prompt the user for expression EXPRESSION
and print its type."
  (interactive "P")
  (cond (prefix
         (ocaml-eglot-type-enclosing--reset)
         (call-interactively #'ocaml-eglot-type-expression))
        ((ocaml-eglot-type-enclosing--session-p)
         (ocaml-eglot-type-enclosing--repeat))
        (t (ocaml-eglot-type-enclosing--call))))

(defun ocaml-eglot-type-annotate ()
  "Annotate the type of the expression at point."
  (interactive)
  (ocaml-eglot-type-enclosing)
  (ocaml-eglot-type-enclosing-annotate))

;; Case Analysis

(defun ocaml-eglot-destruct ()
  "Perform case-analysis at the current point."
  (interactive)
  (if (region-active-p)
      (ocaml-eglot-req--destruct (region-beginning) (region-end))
    (ocaml-eglot-req--destruct (point) (point))))

;; Occurrences

(defun ocaml-eglot-occurrences ()
  "Find all occurrences of the identifier under the cursor."
  (interactive)
  (call-interactively #'xref-find-references))

(defalias 'ocaml-eglot-occurences #'ocaml-eglot-occurrences)

(defun ocaml-eglot-rename ()
  "Rename the symbol at point."
  (interactive)
  (call-interactively #'eglot-rename))

;;; Refactoring

(defun ocaml-eglot-refactor-extract-at-toplevel (&optional prefix)
  "Extract the current region as a toplevel definition.
PREFIX is used to give a name to the extraction."
  (interactive "P")
  (ocaml-eglot-req--server-capable :experimental :ocamllsp :handleRefactorExtract)
  (if (region-active-p)
      (let* ((input-name (if prefix (read-string "Name: ")))
             (extract-name (ocaml-eglot-util--nil-if-blank input-name))
             (range (ocaml-eglot-util--current-range-or-nil))
             (result (ocaml-eglot-req--refactor-extract range extract-name)))
        (ocaml-eglot-util--perform-extraction result))))

;;; Custom command handler

(defun ocaml-eglot--command-next-hole (arguments)
  "Perform the command `ocaml.next-hole' using ARGUMENTS."
  (let* ((range (cl-getf (aref arguments 0) :inRange))
         (start (cl-getf range :start))
         (end (cl-getf range :end)))
    (ocaml-eglot--first-hole-in start end)))

;;; Overriding

;; We use `ocaml-eglot-client-capabilities' to list all the
;; capabilities supported by the client (the editor) and provision
;; them to the server as supported capabilities.

(cl-defmethod eglot-client-capabilities :around (_)
  "Add client capabilities to Eglot for OCaml LSP server."
(let* ((capabilities (copy-tree (cl-call-next-method)))
         (experimental-capabilities
          (if-let* ((previous (cl-getf capabilities :experimental)))
              (copy-hash-table previous)
            (make-hash-table)))
         (commands (append (apply #'vector ocaml-eglot-client-capabilities) nil)))
    (dolist (key commands)
      (puthash key t experimental-capabilities))
    (setq capabilities (plist-put capabilities :experimental experimental-capabilities))))

;; A command can be executed by the server or by the client. The
;; following code analyses the command. If it's a command which must
;; be implemented by the editor (such as `ocaml.next-hole', we execute
;; it, otherwise we leave it to the previous implementation.

(when (fboundp 'eglot-execute)
  (cl-defmethod eglot-execute :around (_ action)
    "Custom handler for performing client commands."
    (pcase (cl-getf action :command)
      ("ocaml.next-hole" (ocaml-eglot--command-next-hole
                          (cl-getf action :arguments)))
      (_ (cl-call-next-method)))))

;; The way `Eglot' handles commands changed between version `29.1' and
;; `30.x', hence the replicate between `eglot-execute' (>= 30) and
;; `eglot-execute-command' (< 30).

(when (fboundp 'eglot-execute-command)
  (cl-defmethod eglot-execute-command :around (_ command arguments)
    "Custom handler for performing client commands (legacy)."
    (pcase command
      ("ocaml.next-hole" (ocaml-eglot--command-next-hole arguments))
      (_ (cl-call-next-method)))))

;;; Handle XRef backend

(defun ocaml-eglot--enable-xref-backend ()
  "Register the OCaml-eglot-xref-backend if it is relevant."
  (when eglot--managed-mode
    (add-hook 'xref-backend-functions #'ocaml-eglot-xref-backend nil t)))

;;; Handle completion

(defun ocaml-eglot--setup-completion ()
  "Add or remove `ocaml-eglot-completion-at-point' as appropriate.
See `ocaml-eglot-use-completion-at-point'."
  (if (and ocaml-eglot-use-completion-at-point eglot--managed-mode)
      (add-hook 'completion-at-point-functions
                #'ocaml-eglot-completion-at-point nil t)
    (remove-hook 'completion-at-point-functions
                 #'ocaml-eglot-completion-at-point t)))

;;; Mode

(defvar ocaml-eglot-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-x") #'ocaml-eglot-error-next)
    (define-key map (kbd "C-c C-l") #'ocaml-eglot-find-definition)
    (define-key map (kbd "C-c C-i") #'ocaml-eglot-find-declaration)
    (define-key map (kbd "C-c C-a") #'ocaml-eglot-alternate-file)
    (define-key map (kbd "C-c C-d") #'ocaml-eglot-document)
    (define-key map (kbd "C-c C-t") #'ocaml-eglot-type-enclosing)
    (define-key map (kbd "C-c |") #'ocaml-eglot-destruct)
    (define-key map (kbd "C-c \\") #'ocaml-eglot-construct)
    (define-key map (kbd "C-c C-p") #'ocaml-eglot-phrase-prev)
    (define-key map (kbd "C-c C-n") #'ocaml-eglot-phrase-next)
    map)
  "Keymap for `ocaml-eglot-mode'.")

(defun ocaml-eglot--setup ()
  "Setup OCaml-eglot."
  (add-hook 'find-file-hook #'ocaml-eglot--file-hook)
  (add-hook 'eglot-managed-mode-hook #'ocaml-eglot--enable-xref-backend nil t)
  (add-hook 'eglot-managed-mode-hook #'ocaml-eglot--setup-completion nil t))

(defun ocaml-eglot--clean ()
  "Clean registered hooks and advice."
  (remove-hook 'find-file-hook #'ocaml-eglot--file-hook)
  (remove-hook 'eglot-managed-mode-hook #'ocaml-eglot--enable-xref-backend t)
  (remove-hook 'eglot-managed-mode-hook #'ocaml-eglot--setup-completion t))

;;;###autoload
(define-minor-mode ocaml-eglot-mode
  "Minor mode for interacting with `ocaml-lsp-server' using `eglot' as a client.
OCaml Eglot provides standard implementations of the various custom-requests
 exposed by `ocaml-lsp-server'."
  :lighter " OCaml-eglot"
  :keymap ocaml-eglot-mode-map
  :group 'ocaml-eglot
  (if ocaml-eglot-mode (ocaml-eglot--setup) (ocaml-eglot--clean)))

;;;###autoload
(defalias 'ocaml-eglot #'ocaml-eglot-mode)
(make-obsolete 'ocaml-eglot 'ocaml-eglot-mode "1.4.0")
(defalias 'ocaml-eglot-setup #'ocaml-eglot--setup)
(make-obsolete 'ocaml-eglot-setup 'ocaml-eglot-mode "1.4.0")
(defvaralias 'ocaml-eglot-hook 'ocaml-eglot-mode-hook)
(make-obsolete-variable 'ocaml-eglot-hook 'ocaml-eglot-mode-hook "1.4.0")
(defvaralias 'ocaml-eglot-map 'ocaml-eglot-mode-map)
(make-obsolete-variable 'ocaml-eglot-map 'ocaml-eglot-mode-map "1.4.0")

(provide 'ocaml-eglot)
;;; ocaml-eglot.el ends here
