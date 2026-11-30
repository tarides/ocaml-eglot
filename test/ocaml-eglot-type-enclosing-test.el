;;; ocaml-eglot-type-enclosing-test.el --- Tests for type enclosing   -*- coding: utf-8; lexical-binding: t -*-

;; Copyright (C) 2026  Xavier Van de Woestyne
;; Licensed under the MIT license.

;;; Commentary:

;; Buttercup tests for the type enclosing session.

;;; Code:

(require 'ocaml-eglot)
(require 'buttercup)

(describe "ocaml-eglot-type-enclosing"
  :var (on-exit requested-verbosities)

  (before-each
    (setq on-exit nil
          requested-verbosities nil)
    (spy-on 'ocaml-eglot-util--current-position-or-range :and-return-value nil)
    (spy-on 'ocaml-eglot-type-enclosing--display)
    (spy-on 'ocaml-eglot-req--type-enclosings
            :and-call-fake
            (lambda (_at _index verbosity)
              (push verbosity requested-verbosities)
              (list :type (format "type-%d" verbosity)
                    :enclosings [(:start 0 :end 1)])))
    (spy-on 'set-transient-map
            :and-call-fake
            (lambda (_map _keep exit-fn) (setq on-exit exit-fn))))

  (defun ocaml-eglot-type-enclosing-test--invoke (command)
    "Simulate the deactivation of the transient map by COMMAND, then run it."
    (let ((this-command command))
      (when on-exit (funcall on-exit))
      (funcall command)))

  (it "starts a session at verbosity 0"
    (with-temp-buffer
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (expect ocaml-eglot-type-enclosing-verbosity :to-equal 0)
      (expect ocaml-eglot-type-enclosing-current-type :to-equal "type-0")))

  (it "increases verbosity when invoked repeatedly"
    (with-temp-buffer
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (expect ocaml-eglot-type-enclosing-verbosity :to-equal 2)
      (expect ocaml-eglot-type-enclosing-current-type :to-equal "type-2")
      (expect requested-verbosities :to-equal '(2 1 0))))

  (it "keeps the session alive after a repetition"
    (with-temp-buffer
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (expect 'set-transient-map :to-have-been-called-times 2)))

  (it "resets the session when another command is invoked"
    (with-temp-buffer
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (ocaml-eglot-type-enclosing-test--invoke #'ignore)
      (expect ocaml-eglot-type-enclosing-types :to-be nil)
      (expect ocaml-eglot-type-enclosing-current-type :to-be nil)
      (ocaml-eglot-type-enclosing-test--invoke #'ocaml-eglot-type-enclosing)
      (expect ocaml-eglot-type-enclosing-verbosity :to-equal 0)))

  (it "resets the session when invoked from another buffer"
    (let ((first (generate-new-buffer "first")))
      (unwind-protect
          (progn
            (with-current-buffer first
              (ocaml-eglot-type-enclosing-test--invoke
               #'ocaml-eglot-type-enclosing))
            (with-temp-buffer
              (ocaml-eglot-type-enclosing-test--invoke
               #'ocaml-eglot-type-enclosing)
              (expect ocaml-eglot-type-enclosing-verbosity :to-equal 0))
            (with-current-buffer first
              (expect ocaml-eglot-type-enclosing-types :to-be nil)))
        (kill-buffer first)))))

(provide 'ocaml-eglot-type-enclosing-test)
;;; ocaml-eglot-type-enclosing-test.el ends here
