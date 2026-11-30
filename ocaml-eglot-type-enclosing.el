;;; ocaml-eglot-type-enclosing.el --- Type Enclosing feature   -*- coding: utf-8; lexical-binding: t -*-

;; Copyright (C) 2024-2026  Xavier Van de Woestyne
;; Licensed under the MIT license.

;; Author: Xavier Van de Woestyne <xaviervdw@gmail.com>
;; Created: 10 January 2025
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Plumbing needed to implement the primitives related to type
;; enclosing commands.

;;; Code:

(require 'cl-lib)
(require 'ocaml-eglot-util)
(require 'ocaml-eglot-req)

(declare-function ocaml-eglot-type-enclosing "ocaml-eglot" (&optional prefix))

;;; Customizable variables

(defcustom ocaml-eglot-type-buffer-name "*ocaml-eglot-types*"
  "The name of the buffer storing types."
  :group 'ocaml-eglot
  :type 'string)

;;; Internal variables

(defvar-local ocaml-eglot-type-enclosing-types nil
  "Current list of enclosings related to types.")

(defvar-local ocaml-eglot-type-enclosing-current-type nil
  "Current type for the current enclosing.")

(defvar-local ocaml-eglot-type-enclosing-offset 0
  "The offset of the requested enclosings.")

(defvar-local ocaml-eglot-type-enclosing-verbosity 0
  "The verbosity of the current enclosing request.")

;;; Key mapping for type enclosing

(defvar ocaml-eglot-type-enclosing-map
  (let ((keymap (make-sparse-keymap)))
    (define-key keymap (kbd "C-<up>") #'ocaml-eglot-type-enclosing-grow)
    (define-key keymap (kbd "C-<down>") #'ocaml-eglot-type-enclosing-shrink)
    (define-key keymap (kbd "C-w") #'ocaml-eglot-type-enclosing-copy)
    (define-key keymap (kbd "M-w") #'ocaml-eglot-type-enclosing-copy)
    (define-key keymap (kbd "C-<right>") #'ocaml-eglot-type-enclosing-increase-verbosity)
    (define-key keymap (kbd "C-<left>") #'ocaml-eglot-type-enclosing-decrease-verbosity)
    (define-key keymap (kbd "C-;") #'ocaml-eglot-type-enclosing-annotate)
    (define-key keymap (kbd "C-e") #'ocaml-eglot-type-enclosing-refactor-extract-at-toplevel)
    (define-key keymap (kbd "C-d") #'ocaml-eglot-type-enclosing-destruct)
    keymap)
  "Keymap for OCaml-eglot's type enclosing transient mode.")

(defvar ocaml-eglot-type-enclosing-buffer-map
  (let ((keymap (make-sparse-keymap)))
    (set-keymap-parent keymap special-mode-map)
    (define-key keymap "g" nil)
    keymap)
  "Keymap for the Type Enclosing Buffer.")

;;; Internal functions

(defun ocaml-eglot-type-enclosing-copy ()
  "Copy the type of the current enclosing to the Kill-ring."
  (interactive)
  (when ocaml-eglot-type-enclosing-current-type
    (message (substitute-quotes "Copied `%s' to kill-ring")
             ocaml-eglot-type-enclosing-current-type)
    (kill-new ocaml-eglot-type-enclosing-current-type)))

(defun ocaml-eglot-type-enclosing-destruct ()
  "Perform case-analysis on the current enclosing."
  (interactive)
  (when-let* ((types ocaml-eglot-type-enclosing-types)
              (_ (length> types 0)))
    (pcase-let ((`(,beg . ,end)
                 (ocaml-eglot-util--range-region
                  (aref types ocaml-eglot-type-enclosing-offset))))
      (ocaml-eglot-req--destruct beg end))))

(defun ocaml-eglot-type-enclosing--with-fixed-offset (&optional prev-verb)
  "Compute the type enclosing for a dedicated offset.
If PREV-VERB is given, the verbosity change ensure that the type is different."
  (let* ((verbosity ocaml-eglot-type-enclosing-verbosity)
         (index ocaml-eglot-type-enclosing-offset)
         (at (ocaml-eglot-util--current-position-or-range))
         (result (ocaml-eglot-req--type-enclosings at index verbosity))
         (type (cl-getf result :type)))
    (when (and prev-verb
               (string= type ocaml-eglot-type-enclosing-current-type))
      (setq ocaml-eglot-type-enclosing-verbosity prev-verb))
    (setq ocaml-eglot-type-enclosing-current-type type)
    (ocaml-eglot-type-enclosing--display type t)))

(defun ocaml-eglot-type-enclosing-increase-verbosity ()
  "Increase the verbosity of the current request."
  (interactive)
  (let ((prev-verbosity ocaml-eglot-type-enclosing-verbosity))
    (setq ocaml-eglot-type-enclosing-verbosity
          (1+ ocaml-eglot-type-enclosing-verbosity))
    (ocaml-eglot-type-enclosing--with-fixed-offset prev-verbosity)))

(defun ocaml-eglot-type-enclosing-decrease-verbosity ()
  "Decrease the verbosity of the current request."
  (interactive)
  (when (> ocaml-eglot-type-enclosing-verbosity 0)
    (setq ocaml-eglot-type-enclosing-verbosity
          (1- ocaml-eglot-type-enclosing-verbosity)))
  (ocaml-eglot-type-enclosing--with-fixed-offset))

(defun ocaml-eglot-type-enclosing-grow ()
  "Growing of the type enclosing."
  (interactive)
  (when ocaml-eglot-type-enclosing-types
    (setq ocaml-eglot-type-enclosing-offset
          (mod (1+ ocaml-eglot-type-enclosing-offset)
               (length ocaml-eglot-type-enclosing-types)))
    (ocaml-eglot-type-enclosing--with-fixed-offset)))

(defun ocaml-eglot-type-enclosing-shrink ()
  "Display the type enclosing of a smaller enclosing if possible."
  (interactive)
  (when ocaml-eglot-type-enclosing-types
    (setq ocaml-eglot-type-enclosing-offset
          (mod (1- ocaml-eglot-type-enclosing-offset)
               (length ocaml-eglot-type-enclosing-types)))
    (ocaml-eglot-type-enclosing--with-fixed-offset)))

(defun ocaml-eglot-type-enclosing-refactor-extract-at-toplevel ()
  "Extract the current enclosing as a toplevel expression."
  (interactive)
  (ocaml-eglot-req--server-capable :experimental :ocamllsp :handleRefactorExtract)
  (when (and ocaml-eglot-type-enclosing-types
             (>= (length ocaml-eglot-type-enclosing-types)
                 ocaml-eglot-type-enclosing-offset))
    (let* ((enclosing (aref ocaml-eglot-type-enclosing-types
                            ocaml-eglot-type-enclosing-offset))
           (result (ocaml-eglot-req--refactor-extract enclosing)))
      (ocaml-eglot-util--perform-extraction result))))

(defun ocaml-eglot-type-enclosing--type-buffer (type-expr)
  "Create buffer with content TYPE-EXPR of the enclosing type buffer."
  ;; We use the current major mode in the type buffer for syntax
  ;; highlighting, but only switch if it has changed.
  (let ((curr-dir default-directory)
        (current-major-mode major-mode))
    (with-current-buffer (get-buffer-create ocaml-eglot-type-buffer-name)
      (read-only-mode 0)
      (unless (eq major-mode current-major-mode)
        (funcall current-major-mode))
      (erase-buffer)
      (insert type-expr)
      (goto-char (point-min))
      (read-only-mode 1)
      (use-local-map ocaml-eglot-type-enclosing-buffer-map)
      (setq default-directory curr-dir))))

(defun ocaml-eglot-type-enclosing--display (type-expr &optional current)
  "Display the type-enclosing for TYPE-EXPR in a dedicated buffer.
If CURRENT is set, the range of the enclosing will be highlighted."
  (ocaml-eglot-type-enclosing--type-buffer type-expr)
  (if (ocaml-eglot-util--text-less-than type-expr 8)
      (message "%s" (with-current-buffer ocaml-eglot-type-buffer-name
                      (font-lock-fontify-region (point-min) (point-max))
                      (buffer-string)))
    (display-buffer ocaml-eglot-type-buffer-name))
  (when (and current (not (equal [] ocaml-eglot-type-enclosing-types)))
    (let ((current (aref ocaml-eglot-type-enclosing-types
                                   ocaml-eglot-type-enclosing-offset)))
      (ocaml-eglot-util--highlight-range current
                                         'ocaml-eglot-highlight-region-face))))

(defun ocaml-eglot-type-enclosing--reset ()
  "Reset local variables defined by the enclosing query."
  (setq ocaml-eglot-type-enclosing-current-type nil)
  (setq ocaml-eglot-type-enclosing-verbosity 0)
  (setq ocaml-eglot-type-enclosing-types nil)
  (setq ocaml-eglot-type-enclosing-offset 0))

(defun ocaml-eglot-type-enclosing--call ()
  "Print the type of the expression under point."
  (ocaml-eglot-type-enclosing--reset)
  (let* ((verbosity ocaml-eglot-type-enclosing-verbosity)
         (index ocaml-eglot-type-enclosing-offset)
         (at (ocaml-eglot-util--current-position-or-range))
         (result (ocaml-eglot-req--type-enclosings at index verbosity))
         (type (cl-getf result :type))
         (enclosings (cl-getf result :enclosings)))
    (setq ocaml-eglot-type-enclosing-types enclosings)
    (setq ocaml-eglot-type-enclosing-current-type type)
    (ocaml-eglot-type-enclosing--display type t)
    (ocaml-eglot-type-enclosing--activate-map)))

(defun ocaml-eglot-type-enclosing--activate-map ()
  "Activate the transient map of a type enclosing session.
The state of the session is reset when the map is deactivated, unless
the next command is `ocaml-eglot-type-enclosing' in the same buffer, in
which case the session continues (with an increased verbosity),
whatever the key used to invoke it."
  (let ((buffer (current-buffer)))
    (set-transient-map ocaml-eglot-type-enclosing-map t
                       ;; The state is buffer-local, and a command in
                       ;; the map may have switched to another buffer.
                       (lambda ()
                         (unless (and (eq this-command
                                          #'ocaml-eglot-type-enclosing)
                                      (eq (current-buffer) buffer))
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (ocaml-eglot-type-enclosing--reset))))))))

(defun ocaml-eglot-type-enclosing--session-p ()
  "Return non-nil if a type enclosing session is active."
  (and ocaml-eglot-type-enclosing-types t))

(defun ocaml-eglot-type-enclosing--repeat ()
  "Continue the current type enclosing session with more verbosity."
  (ocaml-eglot-type-enclosing-increase-verbosity)
  (ocaml-eglot-type-enclosing--activate-map))

(defun ocaml-eglot-type-enclosing-type (&optional verbosity)
  "Return the type of the current enclosing as a string, or nil.
While the transient map of `ocaml-eglot-type-enclosing' is active,
return the type currently displayed.  Otherwise, query the server for
the type of the innermost expression at point, or of the region if it
is active, at VERBOSITY (default 0)."
  (or ocaml-eglot-type-enclosing-current-type
      (cl-getf (ocaml-eglot-req--type-enclosings
                (ocaml-eglot-util--current-position-or-range)
                0 (or verbosity 0))
               :type)))

(defun ocaml-eglot-type-enclosing-annotate ()
  "Type annotate the expression of the current enclosing with its type."
  (interactive)
  ;; TODO: Currently, the type annotation can reach invalid situation,
  ;; like annotating invalid node (like record field or sum parameter).
  ;; We should improve the situation using a dedicated request.
  ;; Currently, the LSP code action is not sufficient because it is
  ;; always based on the first enclosing under the point.
  (when-let* ((result (ocaml-eglot-req--type-enclosings
                       (ocaml-eglot-util--current-position-or-range)
                       ocaml-eglot-type-enclosing-offset
                       ;; We use verbosity as 0 in order to always reach
                       ;; a proper type abbreviation.
                       0))
              (enclosing (aref (cl-getf result :enclosings)
                               ocaml-eglot-type-enclosing-offset))
              (type (cl-getf result :type))
              (beg (eglot--lsp-position-to-point (cl-getf enclosing :start)))
              (end (eglot--lsp-position-to-point (cl-getf enclosing :end))))
    (progn
      (save-excursion
        (goto-char beg)
        (insert ?\())
      (goto-char (+ 1 end))
      (insert " : " type ")"))))

(provide 'ocaml-eglot-type-enclosing)
;;; ocaml-eglot-type-enclosing.el ends here
