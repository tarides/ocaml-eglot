unreleased
======================

- Replace `C-x` for `extract at toplevel` _in enclosing_ by `C-e`
- Fix `xref` definitions/declarations with `Eglot >= 1.26` (removal of `eglot--lsp-xrefs-for-method`) ([#102](https://github.com/tarides/ocaml-eglot/issues/102), [#103](https://github.com/tarides/ocaml-eglot/issues/103))
- Add `ocaml-eglot-completion-at-point`, a `completion-at-point` function using the `ocamllsp/completePrefixAtPos` custom request, and use it for `xref-backend-identifier-completion-table`; set `ocaml-eglot-use-completion-at-point` to use it for completion
- Display long documentation from `ocaml-eglot-document` in a dedicated buffer (`ocaml-eglot-docs-buffer-name`) instead of truncating it in the echo area
- Make `ocaml-eglot-document` report when there is no documentation
- Make `ocaml-eglot-find-type-definition` and co push to xref marker stack.
- Send `$/cancelRequest` for requests abandoned by user input or a quit, following `eglot-advertise-cancellation`, so that abandoned completion requests, and similar, don't queue up on the server
- Support `xref-find-by-kind`, `eglot-find-declaration` and `eglot-find-typeDefinition` with the xref backend, by delegating `xref-backend-xref-kinds` and `xref-backend-xrefs-by-kind` to Eglot

ocaml-eglot 1.4.0
======================
Fri Oct 09 09:10:00 PM CET 2026

- Replace `makel` with `Eldev` as the build tool ([#91](https://github.com/tarides/ocaml-eglot/pull/91))
- Switch test framework from ERT to Buttercup and extend test suite ([#91](https://github.com/tarides/ocaml-eglot/pull/91))
- Remove dead code left over from the xref backend rewrite ([#90](https://github.com/tarides/ocaml-eglot/pull/90))
- Fix `compare-position` nil handling (was always returning 0) ([#90](https://github.com/tarides/ocaml-eglot/pull/90))
- Use `find-file-noselect` in `load-uri` to avoid buffer flicker ([#90](https://github.com/tarides/ocaml-eglot/pull/90))
- Simplify `on-interface` to avoid redundant extension check ([#90](https://github.com/tarides/ocaml-eglot/pull/90))
- Avoid re-initializing major mode on every type display update ([#90](https://github.com/tarides/ocaml-eglot/pull/90))
- Remove `ocaml-eglot-objinfo` in favor to `neocaml-objinfo` ([#92](https://github.com/tarides/ocaml-eglot/pull/92))
- Rename minor mode from `ocaml-eglot` to `ocaml-eglot-mode` (old name kept as alias) ([#93](https://github.com/tarides/ocaml-eglot/pull/93))
- Add `M-w` as a shortcut for copying types in the kill-ring ([#96](https://github.com/tarides/ocaml-eglot/pull/96))
- Add `q` as a shortcut for closing ocaml-eglot-temporary buffer ([#96](https://github.com/tarides/ocaml-eglot/pull/96))
- Add `ocaml-eglot-refactor-extract` to extract region a local definition and attach the feature to `type-enclosing` ([#96](https://github.com/tarides/ocaml-eglot/pull/96))
- Detect typed holes on left of cursor ([#100](https://github.com/tarides/ocaml-eglot/pull/100))
- Fix type-enclosing state not being reset when a command in its transient map switches buffer ([#101](https://github.com/tarides/ocaml-eglot/pull/101))
- Add `ocaml-eglot-type-enclosing-type` ([#101](https://github.com/tarides/ocaml-eglot/pull/101))
- Add `ocaml-eglot-type-enclosing-destruct` (`C-d` for case-analysis of the current enclosing) ([#101](https://github.com/tarides/ocaml-eglot/pull/101))

ocaml-eglot 1.3.0
======================
Wed Feb 25 04:21:45 PM CET 2026

- Allows known compilation artifacts to be displayed via the `ocamlobjinfo` binary ([#56](https://github.com/tarides/ocaml-eglot/pull/56), [#61](https://github.com/tarides/ocaml-eglot/pull/61))
- A total reimplementation of `xref` more suitable for OCaml ([#64](https://github.com/tarides/ocaml-eglot/pull/64))
- Remove `C-c C-c` for `ocaml-eglot-error-prev`, clash with usual `compile` ([#67](https://github.com/tarides/ocaml-eglot/pull/67))
- Rewrite `find/locate` function in term of `xref` ([#73](https://github.com/tarides/ocaml-eglot/pull/73))
- Rewrite `phrase/type-expression` using dedicated custom request instead of tunneling ([#77](https://github.com/tarides/ocaml-eglot/pull/77))
- Remove blocking highlighting for `type-enclosing` ([#83](https://github.com/tarides/ocaml-eglot/pull/83))
- Add `ocaml-eglot-type-annotate` (and `C-;` for annotating the current enclosing) ([#84](https://github.com/tarides/ocaml-eglot/pull/84))
- Add `ocaml-eglot-find-identifier-in-alternate-file` to jump between an identifiers location in the interfaces resp. implementation file ([#87](https://github.com/tarides/ocaml-eglot/pull/87))

ocaml-eglot 1.2.0
======================
Tue Apr 15 11:14:03 PM CEST 2025

- Fix Type-enclosing's buffer update when using `caml-mode` ([#48](https://github.com/tarides/ocaml-eglot/pull/48))
- Add `ocaml-eglot-search-definition`, `ocaml-eglot-search-declaration` and alternative functions ([#45](https://github.com/tarides/ocaml-eglot/pull/45))
- Fix some warnings on byte-compilation ([#40](https://github.com/tarides/ocaml-eglot/pull/40))
- Fix error on on `ocaml-eglot-construct` ([#42](https://github.com/tarides/ocaml-eglot/pull/40))
- `ocaml-eglot-alternate-file` now visits file in other window when prefix argument is set ([#51](https://github.com/tarides/ocaml-eglot/pull/51))
- Add error-handling for jsonrpc-request ([#52](https://github.com/tarides/ocaml-eglot/pull/52))
- Maintain more diagnostics for location failure ([#52](https://github.com/tarides/ocaml-eglot/pull/52))
- Fix hole cycle navigation ([#53](https://github.com/tarides/ocaml-eglot/pull/53))
- Rely on custom request (if it is available) for managing holes ([#53](https://github.com/tarides/ocaml-eglot/pull/53))
- Implementation of support for experimental client commands (and implementation of `ocaml.next-hole` in the presence of the `ocaml-eglot-destruct` action) ([#54](https://github.com/tarides/ocaml-eglot/pull/54))

ocaml-eglot 1.1.0
======================
Fri Mar 28 01:27:46 PM CET 2025

- A first support for `flycheck` ([#29](https://github.com/tarides/ocaml-eglot/pull/29), [#33](https://github.com/tarides/ocaml-eglot/pull/33) and [#37](https://github.com/tarides/ocaml-eglot/pull/37))
- Use a more efficient way to ensure that a vector is empty ([#27](https://github.com/tarides/ocaml-eglot/pull/27))
- Made the mode-line "lighter" more conventional ([#26](https://github.com/tarides/ocaml-eglot/pull/26))

ocaml-eglot 1.0.0
=================
Fri Jan 17 04:50:35 PM CET 2025

- First release of `ocaml-eglot`
  ([#1](https://github.com/tarides/ocaml-eglot/pull/1),
  [#2](https://github.com/tarides/ocaml-eglot/pull/2),
  [#3](https://github.com/tarides/ocaml-eglot/pull/3),
  [#4](https://github.com/tarides/ocaml-eglot/pull/4),
  [#5](https://github.com/tarides/ocaml-eglot/pull/5),
  [#6](https://github.com/tarides/ocaml-eglot/pull/6),
  [#7](https://github.com/tarides/ocaml-eglot/pull/7),
  [#8](https://github.com/tarides/ocaml-eglot/pull/8),
  [#9](https://github.com/tarides/ocaml-eglot/pull/9),
  [#10](https://github.com/tarides/ocaml-eglot/pull/10),
  [#11](https://github.com/tarides/ocaml-eglot/pull/11),
  [#12](https://github.com/tarides/ocaml-eglot/pull/12),
  [#13](https://github.com/tarides/ocaml-eglot/pull/13),
  [#14](https://github.com/tarides/ocaml-eglot/pull/14),
  [#16](https://github.com/tarides/ocaml-eglot/pull/16),
  [#18](https://github.com/tarides/ocaml-eglot/pull/18),
  [#19](https://github.com/tarides/ocaml-eglot/pull/19),
  [#20](https://github.com/tarides/ocaml-eglot/pull/20),
  [#21](https://github.com/tarides/ocaml-eglot/pull/21),
  [#22](https://github.com/tarides/ocaml-eglot/pull/22))
