# lisp-source-protocol

Lossless Common Lisp source trees on [Eclector](https://github.com/s-expressionists/Eclector), for static analysis and structural editing. Nick: `stack-lisp-source`. First pillar of [`lisp-mcp`](https://github.com/egao1980/lisp-mcp).

- **Never evaluates.** `#.` yields a `read-eval-placeholder` plus a `read-time-eval-refused` signal; `#S` is not constructed.
- **Never interns.** Symbols are `symbol-token`s (package string / `:current` / `:keyword` / `nil`, name). Unknown packages are fine.
- **Lossless.** Every node is a range of the original text; comments and `#|…|#` are `trivia-node`s. Every non-whitespace character is covered.
- **Reader conditionals are source.** Every `#+`/`#-` form is a `:feature-conditional` expression whatever the features: an excluded one (`feature-excluded-p`) is a form like an included one, and its branch is re-read as plain Lisp, so paths, outlines, definition locators, references and edits see every branch. A branch in another implementation's reader syntax stays one opaque form, its text kept. Reader errors inside an excluded branch (`#+ccl (#_NSLog x)` on SBCL) are `:note` diagnostics, so the file stays clean (0.2.10). Features only decide `node-value` and `feature-excluded-p`.
- **Other readtables' syntax is opaque (0.5.0).** A file may use reader macros the standard readtable lacks (`#w(…)`, `#?"…"`, `#@x`, or `[…]` / `{…}` after `in-readtable`). Their syntax is not understood: each region is one `:opaque` form (value an `opaque-placeholder`, its `-text` as written, no children) plus a `:note` diagnostic `:opaque-syntax` ("read opaquely"). The file stays clean, so outline, locators, references and every edit work around and on such forms; a region's bytes change only when an edit replaces, moves or deletes the form holding it, and lines inside a `#x(…)` / `#x[…]` / `#x{…}` / `#x"…"` region are never re-indented (a bare `[…]` / `{…}` region is indented like code). See [Extension syntax](#extension-syntax).
- **Numbers out of range.** A number token the host cannot represent (`1d999`) is a `number-out-of-range` reader error on that token, read as 0; `read-source` never lets an `arithmetic-error` out (0.2.10). A huge exponent (`1.0e-10000000`) takes no longer than any other token (0.5.6).
- **Broken files stay navigable.** A form that runs into end of input is re-read up to the next column-0 `(` or `#+`/`#-`, so one typo damages one form. Each problem becomes an `imbalance` (kind, opener, suggested fix offset, confidence). Paren-count plus indentation inference, parinfer-style.

```lisp
(asdf:load-system "lisp-source-protocol")

(let ((ps (stack-lisp-source:read-source
           "(defun a (x)
  (let ((y 1)))
    (+ x y)))
(defun b () 2)")))
  (values (mapcar #'stack-lisp-source:node-text (stack-lisp-source:parsed-source-forms ps))
          (stack-lisp-source:parsed-source-imbalances ps)))
;; => ("(defun a (x) …" "(defun b () 2)")
;;    (#<IMBALANCE :EXTRA-CLOSE x1 form@0 fix@27 :MEDIUM>)   ; the early ) of the LET
```

| API | |
|-----|--|
| `read-source` / `read-source-file` | → `parsed-source` (`-forms`, `-nodes`, `-diagnostics`, `-imbalances`, `-hash`, `-clean-p`) |
| `readtable-declaration-at` | the top-level `(in-readtable x)` / `(setf *readtable* …)` (also in `eval-when` / `progn`) in effect at an offset, or NIL for the standard readtable (0.5.0) |
| `node-kind` / `-start` / `-end` / `-children` / `-forms` / `-parent` / `-path` / `-text` / `-hash` / `-recovered-p` | node accessors |
| `locate` | A pattern (below): a list form, `(:pattern form)` or a string starting with `(`. Shorthand: `(:path 0 2)`, `(:offset n)`, `(:line l :column c)` (on a top-level comment: its comment block), `(:comment l [last])`, `(:definition "defmethod" "print-object" "(my-class t)")`, `(:hash h)`, `(:select …)`; strings `path:0.2`, `line:12[:col]`, `offset:N`, `hash:H`, `comment:N[-M]`, `defun foo`, or a string selector (`string-locator`). A list headed by one of those keywords is that locator, any other list a pattern. `ambiguous-locator` offers `use-value` |
| patterns (0.4.0) | The main locator: an S-expression with holes, read without evaluation or interning (`read-pattern`). `_` one form, `__` one or more, `___` zero or more; symbols match by name in any package, strings / numbers / characters by value. `(:target P)` marks the node to return (default: the whole match); `(:deep P)` P anywhere below this list; roles `(:args)` `(:doc)` `(:decls)` `(:body)` stand for those forms (each also takes the forms before it); `(:quote F)` matches F literally. A list headed by any other keyword is data: `(:file "x")`, `(:feature :sbcl (:require _))`. Quote a head an operator also names, `((:quote :body) ___)`, and in `(:in C P)` a C headed by a locator kind, `((:quote :path) ___)`. A miss on a keyword head one typo from an operator adds `did you mean (:target …)?`. Context: `(:in C P)` searches P below the one node C finds (C a pattern, any locator string, or a locator list such as `(:definition defun foo)` or `(:select "defun foo/let")`; a malformed one is `bad-selector`, 0.4.7), `(:near LINE P)` orders matches by distance from LINE and takes the nearest; pick: `(:nth N P)` (negative from the end). Nested inside out: `(:near 120 (:in "defun foo" (setf x _)))`, `(:in (defun foo ___) (:nth 2 (let ___)))`. A miss shows how far the closest form matched. `pattern-nodes`, `node-selector` (node → shortest pattern text: `(defun foo ___)`, `(setf a y)`, `(:nth -1 (let ___))`, `(:in … …)`) |
| string selectors (0.3.0) | `parse-selector`, `select-nodes`, `selector-pattern` (the same nodes as a pattern). Steps joined by `/` (child) or `//` (any depth; leading `//`: anywhere): `let`, `*`, `defun foo`, `defmethod area (circle)`, a pattern step `(x ___)` (also looks into bindings / slot lists), `:depends-on` (the value after it), `"x"`, roles `@body @args @doc @decls` (`*role-table*`; project `&body` macros from `operator-indentation`). No picks: 0.4.0 dropped `[n]` and `~L` for `(:nth …)` / `(:near …)` |
| `insertion-point`, `insert-at` | `where` `:first` / `:last`: a role target (`…/@body`, or a pattern's `(:target (:body))`) is its forms (empty: after docstring / declarations / lambda list); `@args` and a `defclass` `@body` are the list itself; any other list: first right after its head, last after its last element |
| `outline` | top-level definitions with docstring, lambda list, package; also inside top-level wrappers (`progn`, `let`, `with-…`, project `&body` macros) |
| `comment-blocks` / `comment-block-at` / `comment-block-p` | consecutive own-line `;` / `#| |#` comments as one `:comment-block` node; `replace-node` (comments and/or forms) and `delete-node` take it, other structural ops refuse it |
| `build-package-model` / `resolve-symbol-token` / `package-at` | static package model from `defpackage` / `define-package` (`:use`, `:import-from`, `:shadow`, `:local-nicknames`, nicknames); host packages via `find-package` (lookup only). A model holds names and places (`package-info-path`, `-start`, `-end`, `-line`, `-column`), no parsed source (0.6.0) |
| `add-package-source` / `package-infos` + `add-package-info` | fill a model (`(build-package-model '())`) one source at a time, or from the `package-info`s an index keeps for each file |
| `find-references` / `find-definitions` | across the sources given (last argument, since 0.6.0), by resolved package + name; includes `defpackage` designators |
| `lint` / `*lint-rules*` / `run-lint-rule` | `:unused-variable` `:missing-in-package` `:undefined-export` `:missing-docstring` `:asd-missing-component`; add a rule with an `eql` method |
| `*source-features*` | feature list for `#+`/`#-` (default host `*features*`), compared by name: sets `feature-excluded-p`, never which forms exist |
| `feature-excluded-p` / `feature-conditional-forms` / `feature-prefix` | an excluded `#+`/`#-`; a conditional's branch nodes; the `#-sbcl` prefix text a branch form sits under |

## Extension syntax

lisp-mcp#135. Nothing is evaluated and no readtable is loaded: one simple rule finds where each region ends.

- **Where a region starts.** At `#`, optional digits, then a character `C` the standard readtable has no dispatch function for (`#w`, `#?`, `#@`, `#_`, `#{`, `#[`, `#"`). And, after a top-level form that selects another readtable, at a `[` or `{` that starts a token. Selecting forms: `(in-readtable x)` in any package (named-readtables' convention) and `(setf *readtable* …)` / `(setq *readtable* …)`, at top level or inside `eval-when` / `progn`. `(in-readtable :standard)`, `(in-readtable :common-lisp)` and `(setf *readtable* (copy-readtable nil))` switch back. Without such a form `[` and `{` are ordinary constituents, as in plain CL.
- **Where it ends.** After `C` (or at the bracket itself): `(`, `[` or `{` run to the matching closer of the same kind (only that kind nests; Lisp strings, `;` and `#| |#` comments, `#\x` and `\x` inside are skipped); `"` runs to the next unescaped `"`; anything else runs to the end of the token (whitespace or one of `( ) " ' \` , ;`).
- **`read-source :extended-syntax t`** reads as if another readtable were selected from the start. Edit input that does not read clean in standard syntax is retried this way, so code such as `(g {a, b})` goes into a file that selected a readtable.
- **When the rule guesses wrong.** The rule knows Lisp's comments and strings, not the region's own. A closer inside the region's own comment or string syntax (WAT's `(; ) ;)`, cl-interpol's `#?/a)b/`) ends or extends the region in the wrong place. A region with no end before end of input is the reader error `opaque-region-unterminated` (`recover` reads the opener alone); a region that ends early leaves a stray closer, also a reader error. Either way the file is not clean, `source-check` shows the error, and `verify-plan` refuses any edit that would add a problem (`edit-would-unbalance`, `edit-input-unreadable`): nothing broken is ever written. Edits elsewhere in that file still work, keeping the misread text as it is.
- **In excluded branches** (`#+ccl (#_NSLog x)` read on SBCL) the branch is re-read with the same rule, so its forms are visible with `#_NSLog` as an opaque form. In an included branch the same syntax is an opaque form with a note, no longer an error.

## Structural editing

Operations never write text: each returns an `edit-plan` (non-overlapping replacements + expected top-level form delta). `verify-plan` re-reads the result and signals `edit-would-unbalance` if it adds a reader error or imbalance, or changes the form count unexpectedly. `commit-plan` verifies, checks `:expected-hash` and the file on disk (`stale-source`, `continue` restart), writes atomically and returns an `edit-result` with a unified diff. `squash-plans` folds a chain of plans (each made against the verified result of the one before) into one plan against the first source, for a batch that is verified and written once (0.2.12).

```lisp
(let* ((ps (stack-lisp-source:read-source-file "src/foo.lisp"))
       (node (stack-lisp-source:locate ps '(:definition "defun" "frob"))))
  (stack-lisp-source:commit-plan
   (stack-lisp-source:replace-node ps node "(defun frob (x) (1+ x))")
   :expected-hash (stack-lisp-source:parsed-source-hash ps)))
```

| Ops | |
|-----|--|
| `replace-node` `insert-before` `insert-after` `delete-node` | input text must read clean (`edit-input-unreadable`); every `#+`/`#-` form in it is written and counted, whatever the features; its comments (`;`, `#|…|#`, trailing) are written where they were; inserted code is re-indented in place (see below) |
| `wrap-node` `splice-node` `raise-node` `transpose-nodes` | `wrap-node` re-indents the wrapped form |
| `move-node` | to before/after a target form, in the same file (one plan) or another (two plans: verify both, then commit) |
| `slurp-forward` / `-backward`, `barf-forward` / `-backward` | proper `(…)` lists only |
| `rename-symbol` | one plan per file of the sources given; keeps package prefixes and case style; covers `defpackage` designators |
| `add-export` | appends in the existing designator style, or adds an `(:export …)` option |
| `repair-parens` | applies an `imbalance` fix; accepted only if problems decrease |

Layout of inserted code: after a top-level form it goes after a blank line; before one, it goes above the `;` comment lines that belong to that form, then a blank line. Forms the code puts on one line are split onto their own lines there (and in a list laid out one per line); otherwise the code keeps its own line breaks. Inside a list it goes on its own line, at the column of the siblings on their own lines, when the neighbouring sibling is on another line, or the anchor is last (first) and starts its line, or the code spans lines; else on the anchor's line. A comment that ends the anchor's line stays there; one after the last inserted form follows the closing parens; code that would end up after a comment moves to the next line. `move-node` and `slurp-forward` / `-backward` place a form that lands first or last the same way.

Insert, delete, transpose and move on the form of a `#+`/`#-` branch act on the whole conditional, prefix included. Refused with `edit-not-applicable`: other sibling edits under `#+`/`#-` (the feature expression, slurp / barf), quote or backquote prefixes, the consing dot, dotted lists. Nodes built by recovery signal `edit-on-recovered-node` (`continue` to force).

## Indentation

Code an edit inserts goes through `indent-code` (`*reindent*` nil only shifts continuation lines). It starts from the lists open where the code goes (`indent-state`), so a replaced `labels` binding or `handler-case` clause indents as one, and new elements of that list line up with the siblings already on their own lines. The rules follow the Emacs/SLIME style (SLIME's `slime-cl-indent`):

- an operator with *N* distinguished arguments indents them by 4 and its body by 2: `defun` 2, `handler-case` (clauses get their own body indent), `flet`/`labels`/`macrolet` (local definitions get `defun` bodies), `let`/`let*`/`handler-bind`/`restart-bind`/`symbol-macrolet` (bindings: a value on its own line goes 2 in), unknown `def*` 2, `with-*` / `do-*` 1;
- lambda lists (0.2.8, #17) indent as SLIME's `&lambda`: a parameter lines up with the first one, or 2 past the nearest `&key` / `&optional` / `&body` … before it; a line starting with a lambda-list keyword goes one past the paren. That covers `defun`, `defmacro`, `defgeneric`, `defmethod` (its first list), `lambda`, `named-lambda`, `destructuring-bind`, `multiple-value-bind` and local definitions; `unwind-protect` puts its protected form 5 in (`(:special 1 5)`, Swank's `(5 &body)`);
- `cond` clauses go 2 in from the paren, or line up with the first clause when it is on the `cond` line (`(:rest 2)`);
- a call aligns its arguments with the first argument on the operator's line (or with a keyword/value run there), else one past the paren;
- data (quoted lists, vectors, keyword or non-symbol heads) aligns with the first element;
- `loop` (0.2.9, #21) follows SLIME's `lisp-indent-loop` with its default settings when the input is flush-left, that is when its first clause line is at or left of the `loop` paren: clauses line up under the first one, a `when` / `if` / `unless` / `else` clause indents what follows by 2, `in` / `on` / `using` / `=` … lines go 2 past the clause they continue, `and` takes the column of the clause above, forms after `do` / `finally` / `initially` line up past it (2 past the line when `do` ends it, 3 past `do` when `do` is alone), `(loop` at the end of its line puts clauses 2 in, and a simple `(loop (form) …)` lines its forms up. Otherwise (`:preserve`) the loop keeps the input's clause layout, so a moved loop stays as it was. SLIME's look back at an earlier line's indentation is taken from the loop's own elements on that line, which differs only when such a line starts inside a nested form;
- comment lines indent like code. Emacs's `indent-region` does that for `;;` lines only: a line starting with a single `;` goes to `comment-column` (40) and a `;;;` line keeps its indentation (`lisp-indent-line` in lisp-mode.el); a `;` comment after code is never moved. Bind `*comment-column*` to 40 for that behaviour;
- lines starting inside a string or `#|…|#` are untouched; moving a form never shifts them either.

`set-indentation` takes an integer, `:local-definitions`, `:bindings`, `:preserve`, `:loop`, `(:clauses N)`, `(:rest N)`, `(:special N COLUMN)` or a Swank-style spec (`(4 4 &body)`; `(5 &body)` is `(:special 1 5)`); `learn-indentation` reads the `&body` position of every `defmacro` in a set of sources, keyed by the macro's home package (0.4.1): a call indents that way where its operator resolves to that macro in the package in effect (`*indentation-package*`; edits take it from the file's `in-package`), by bare name only where the package is unknown; `reset-indentation` restores the table.

Against Emacs 29 with `slime-cl-indent` on 157 files (alexandria, bordeaux-threads, usocket, http-backend-async, this repo's `src/`), 83 % of top-level forms re-indent exactly as SLIME does, and 12 % of lines differ (0.2.5: 81 % and 18 %). 0.2.8 lines lambda lists and `unwind-protect` up as SLIME does: on the flush-left `src/` of this repo, event-backend-libuv and process-protocol (25 files, 3961 lines) the differing lines drop from 538 to 494. Most of the rest: RT-style `deftest` (SLIME's generic `def*` rule; Rove's `deftest` is 1, as Swank reports it), arguments after a `,`, `loop` clauses (0.2.9 follows SLIME's loop rule on flush-left input) and single-`;` comment lines (code column by default; see `*comment-column*`). 0.2.9 check without Emacs: re-indenting the flush-left top-level forms of alexandria that contain a `loop` (738 lines) gives 187 lines that differ from the original layout, against 318 with 0.2.8.

## Test

```bash
ros -e '(asdf:test-system "lisp-source-protocol")' -q
# whole-tree corpus + mutation study (hidden dirs skipped):
LISP_SOURCE_CORPUS=~/Projects/cl-workspace ros run -- --dynamic-space-size 4096 \
  --non-interactive --eval '(asdf:test-system "lisp-source-protocol")'
```

Workspace run (2026-11-06): 2,906 files fully covered; 25,042 single-paren mutations — 99.7 % keep every other top-level form byte-identical, 100 % detected, 91.5 % fix within 2 lines; 34,256 random structural operations verified, none left a file unclean. 0.2.0 (2026-11-07), with move, re-indenting wrap and multi-line replace added to the random set: 39,875 verified, 15,708 refused, none unclean.

## License

MIT
