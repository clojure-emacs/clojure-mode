[![CI](https://github.com/clojure-emacs/clojure-mode/actions/workflows/ci.yml/badge.svg)](https://github.com/clojure-emacs/clojure-mode/actions/workflows/ci.yml)
[![MELPA][melpa-badge]][melpa-package]
[![MELPA Stable][melpa-stable-badge]][melpa-stable-package]
[![NonGNU ELPA](https://elpa.nongnu.org/nongnu/clojure-mode.svg)](https://elpa.nongnu.org/nongnu/clojure-mode.html)
[![Discord](https://img.shields.io/badge/chat-on%20discord-7289da.svg?sanitize=true)](https://discord.com/invite/nFPpynQPME)
[![License GPL 3][badge-license]][copying]

# Clojure Mode

`clojure-mode` is an Emacs major mode that provides font-lock (syntax
highlighting), indentation, navigation and refactoring support for the
[Clojure(Script) programming language](https://clojure.org).

`clojure-mode` requires Emacs 27.1+.

> [!IMPORTANT]
>
> This documentation tracks the `master` branch of `clojure-mode`. Some of the
> features and settings discussed here might not be available in older releases
> (including the current stable release). Please, consult the relevant git tag
> (e.g. [5.20.0](https://github.com/clojure-emacs/clojure-mode/tree/v5.20.0)) if
> you need documentation for a specific `clojure-mode` release.

## Installation

Available on [NonGNU ELPA][], [MELPA Stable][] and [MELPA][].

NonGNU ELPA is configured by default in Emacs 28+, so `package-install`
will work out of the box without adding any package archives. MELPA
Stable is another good option as it has the latest stable version.
MELPA has a development snapshot for users who don't mind (infrequent)
breakage but don't want to run from a git checkout.

[NonGNU ELPA]: https://elpa.nongnu.org/nongnu/clojure-mode.html

You can install `clojure-mode` using the following command:

<kbd>M-x</kbd> `package-install` <kbd>[RET]</kbd> `clojure-mode` <kbd>[RET]</kbd>

or if you'd rather keep it in your dotfiles:

```el
(unless (package-installed-p 'clojure-mode)
  (package-install 'clojure-mode))
```

If the installation doesn't work try refreshing the package list:

<kbd>M-x</kbd> `package-refresh-contents`

## Bundled major modes

The `clojure-mode` package actually bundles together several major modes:

- `clojure-mode` is a major mode for editing Clojure code (ClojureCLR's `.cljr` source files included)
- `clojurescript-mode` is a major mode for editing ClojureScript code
- `clojurec-mode` is a major mode for editing `.cljc` source files
- `clojuredart-mode` is a major mode for editing ClojureDart `.cljd` source files
- `jank-mode` is a major mode for editing Jank `.jank` source files
- `joker-mode` is a major mode for editing Joker `.joke` source files
- `edn-mode` is a major mode for editing EDN `.edn` data files

All the major modes derive from `clojure-mode` and provide more or less the same
functionality.  Differences can be found mostly in the font-locking -
e.g. ClojureScript has some built-in constructs that are not present in Clojure.

`edn-mode` is a bit different from the other derived modes -- it's tailored for
data files rather than code. It disables indent specs and forces the
`always-align` indent style, resulting in simpler indentation appropriate for
data structures.

The proper major mode is selected automatically based on the extension of the
file you're editing.

Having separate major modes gives you the flexibility to attach different hooks
to them and to alter their behavior individually (e.g. add extra font-locking
just to `clojurescript-mode`) .

Note that all modes derive from `clojure-mode`, so things you add to
`clojure-mode-hook` and `clojure-mode-map` will affect all the derived modes as
well.

## Configuration

In the spirit of Emacs, pretty much everything you can think of in `clojure-mode` is configurable.

To see a list of available configuration options do `M-x customize-group RET clojure`.

### Indentation options

The default indentation rules in `clojure-mode` are derived from the
[community Clojure Style Guide](https://guide.clojure.style).
Please, refer to the guide for the general Clojure indentation rules.

If you'd like to use the alternative "fixed/tonsky" indentation style you should
update your configuration accordingly:

``` el
(setq clojure-indent-style 'always-indent
      clojure-indent-keyword-style 'always-indent
      clojure-enable-indent-specs nil)
```

Read on for more details on the available indentation-related configuration options.

#### Indentation of docstrings

By default multi-line docstrings are indented with 2 spaces, as this is a
somewhat common standard in the Clojure community. You can however adjust this
by modifying `clojure-docstring-fill-prefix-width`. Set it to 0 if you don't
want multi-line docstrings to be indented at all (which is pretty common in most lisps).

#### Indentation of function forms

The indentation of function forms is configured by the variable
`clojure-indent-style`. It takes three possible values:

- `always-align` (the default)

```clj
(some-function
 10
 1
 2)
(some-function 10
               1
               2)
```

- `always-indent`

```clj
(some-function
  10
  1
  2)
(some-function 10
  1
  2)
```

- `align-arguments`

```clj
(some-function
  10
  1
  2)
(some-function 10
               1
               2)
```

> [!NOTE]
>
> Prior to clojure-mode 5.10, the configuration options for `clojure-indent-style` used to be
> keywords, but now they are symbols. Keywords will still be supported at least until clojure-mode 6.

#### Indentation of keywords

Similarly we have the `clojure-indent-keyword-style`, which works in the following way:

- `always-align` (default) -  All
    args are vertically aligned with the first arg in case (A),
    and vertically aligned with the function name in case (B).

``` clojure
(:require [foo.bar]
          [bar.baz])
(:require
 [foo.bar]
 [bar.baz])
```

- `always-indent` - All args are indented like a macro body.

``` clojure
(:require [foo.bar]
   [bar.baz])
(:x
   location
   0)
```

- `align-arguments` - Case (A) is indented like `always-align`, and
    case (B) is indented like a macro body.

``` clojure
(:require [foo.bar]
          [bar.baz])
(:x
   location
   0)
```

#### Indentation of macro forms

The indentation of special forms and macros with bodies is controlled via
`put-clojure-indent` and `define-clojure-indent`.
Nearly all special forms and built-in macros with bodies have special indentation
settings in `clojure-mode`. You can add/alter the indentation settings in your
personal config.

Indent specs use a **modern tuple format** shared with `clojure-ts-mode`:

| Spec | Meaning |
| ---- | ------- |
| `'((:block N))` | First N args are special, rest indented as body |
| `'((:inner 0))` | All args indented as body (like `defn`) |
| `'((:inner D))` | Body-style indent at nesting depth D |
| `'((:inner D I))` | Body-style at depth D, only at position I |

You can combine multiple rules. For example, let's say you want to indent `->>` and `->` like this:

```clojure
(->> something
  ala
  bala
  portokala)
```

You can do so by putting the following in your config:

```el
(put-clojure-indent '-> '((:block 1)))
(put-clojure-indent '->> '((:block 1)))
```

This means that the body of the `->/->>` is after the first argument.

A more compact way to do the same thing is:

```el
(define-clojure-indent
  (-> '((:block 1)))
  (->> '((:block 1))))
```

To indent something like a definition (`defn`) you can do something like:

``` el
(put-clojure-indent '>defn '((:inner 0)))
```

You can also specify different indentation settings for symbols
prefixed with some ns (or ns alias):

```el
(put-clojure-indent 'do '((:block 0)))
(put-clojure-indent 'my-ns/do '((:block 1)))
```

**Note:** A legacy format using integers (e.g., `1`), keywords (`:defn`), and
positional lists (e.g., `'(1 ((:defn)) nil)`) is also accepted for backward
compatibility. It will be removed in clojure-mode 6.

##### Backtracking (contextual) indentation

Certain macros and special forms (e.g. `letfn`, `deftype`,
`extend-protocol`) contain *nested* sub-forms that each need their
own indentation style.  For these, `clojure-mode` uses **backtracking
indentation**: when indenting a line, it walks up the sexp tree to
find a parent form with an indent spec, then uses the current
position within that spec to decide how to indent.

Multi-rule specs combine `:block` and `:inner` rules to control
nested indentation. For example, `letfn` uses `'((:block 1) (:inner 2 0))`:

```clojure
(letfn [(twice [x]        ;; (:block 1) → 1 special arg (the binding vector)
          (* x 2))        ;; (:inner 2 0) → at depth 2, inside argument 0 (the
        (thrice [x]       ;;   binding vector), use body-style indentation
          (* x 3))]
  (+ (twice 5)            ;; after the block arg → body indentation
     (thrice 5)))
```

And `defrecord` uses `'((:block 2) (:inner 1))`:

```clojure
(defrecord MyRecord       ;; (:block 2) → 2 special args (name + fields)
    [field1 field2]
  SomeProtocol            ;; (:inner 1) → nested sub-forms at depth 1
  (some-method [this]     ;;   get body-style indentation
    (do-stuff this)))
```

Here are the built-in multi-rule specs:

```el
(define-clojure-indent
  (letfn          '((:block 1) (:inner 2 0)))
  (deftype        '((:block 2) (:inner 1)))
  (defrecord      '((:block 2) (:inner 1)))
  (defprotocol    '((:block 1) (:inner 1)))
  (definterface   '((:block 1) (:inner 1)))
  (reify          '((:inner 0) (:inner 1)))
  (proxy          '((:block 2) (:inner 1)))
  (extend-protocol '((:block 1) (:inner 1)))
  (extend-type    '((:block 1) (:inner 1)))
  (specify        '((:block 1) (:inner 1)))
  (specify!       '((:block 1) (:inner 1))))
```

This format is shared with `clojure-ts-mode`. It also follows the same
rules as the `:style/indent` metadata specified by [cider-nrepl][].
For more details on writing indent specifications, see
[this document](https://docs.cider.mx/cider/indent_spec.html).

Backtracking is controlled by `clojure-use-backtracking-indent`
(default `t`) and limited to `clojure-max-backtracking` levels
(default 3).  Disabling backtracking will break indentation for
all forms with multi-rule specs.

The indentation of [special
arguments](https://docs.cider.mx/cider/indent_spec.html#special-arguments) is
controlled by `clojure-special-arg-indent-factor`, which by default indents
special arguments a further `lisp-body-indent` when compared to ordinary
arguments.

An example of the default formatting is:

```clojure
(defrecord MyRecord
    [my-field])
```

Note that `defrecord` has two special arguments, followed by the form's body -
namely the record's name and its fields vector.

Setting `clojure-special-arg-indent-factor` to 1, results in:

```clojure
(defrecord MyRecord
  [my-field])
```

You can completely disable the effect of indentation specs like this:

``` el
(setq clojure-enable-indent-specs nil)
```

#### Indentation of Comments

`clojure-mode` differentiates between comments like `;`, `;;`, etc.
By default `clojure-mode` treats `;` as inline comments and *always* indents those.
You can change this behaviour like this:

```emacs-lisp
(add-hook 'clojure-mode-hook (lambda () (setq-local comment-column 0)))
```

You might also want to change `comment-add` to 0 in that way, so that Emacs comment
functions (e.g. `comment-region`) would use `;` by default instead of `;;`.

> [!TIP]
>
> Check out [this section](https://guide.clojure.style/#comments) of the Clojure
> style guide to understand better the semantics of the different comment levels
> and why `clojure-mode` treats them differently by default.

#### Top-level forms inside `(comment ...)`

By default, `beginning-of-defun` and related navigation treat the entire
`(comment ...)` form as one top-level form. If you'd prefer the forms *inside*
`comment` to be treated as top-level (e.g. for evaluation with CIDER), you
can enable this:

```el
(setq clojure-toplevel-inside-comment-form t)
```

### Vertical alignment

You can vertically align sexps with `C-c C-a`. For instance, typing
this combo on the following form:

```clj
(def my-map
  {:a-key 1
   :other-key 2})
```

Leads to the following:

```clj
(def my-map
  {:a-key     1
   :other-key 2})
```

This can also be done automatically (as part of indentation) by
turning on `clojure-align-forms-automatically`. This way it will
happen whenever you select some code and hit `TAB`.

Several customization options control alignment behavior:

- `clojure-align-forms-automatically` - enable automatic alignment during indentation
- `clojure-align-binding-forms` - list of forms with binding pairs to align (e.g. `let`, `loop`, `for`)
- `clojure-align-cond-forms` - list of cond-like forms to align (e.g. `cond`, `condp`, `case`)
- `clojure-align-separator` - controls whether blank lines prevent alignment within an expression
- `clojure-align-reader-conditionals` - when non-nil, align reader conditionals as if they were maps

### Font-locking

`clojure-mode` features static font-locking (syntax highlighting) that you can
extend yourself if needed. As typical for Emacs, it's based on regular
expressions. You can find the default font-locking rules in
`clojure-font-lock-keywords`. Here's how you can add font-locking for built-in
Clojure functions and vars:

``` el
(defvar clojure-built-in-vars
  '(;; clojure.core
    "accessor" "aclone"
    "agent" "agent-errors" "aget" "alength" "alias"
    "all-ns" "alter" "alter-meta!" "alter-var-root" "amap"
    ;; omitted for brevity
    ))

(defvar clojure-built-in-dynamic-vars
  '(;; clojure.test
    "*initial-report-counters*" "*load-tests*" "*report-counters*"
    "*stack-trace-depth*" "*test-out*" "*testing-contexts*" "*testing-vars*"
    ;; clojure.xml
    "*current*" "*sb*" "*stack*" "*state*"
    ))

(font-lock-add-keywords 'clojure-mode
                        `((,(concat "(\\(?:\.*/\\)?"
                                    (regexp-opt clojure-built-in-vars t)
                                    "\\>")
                           1 font-lock-builtin-face)))

(font-lock-add-keywords 'clojure-mode
                        `((,(concat "\\<"
                                    (regexp-opt clojure-built-in-dynamic-vars t)
                                    "\\>")
                           0 font-lock-builtin-face)))

```

**Note:** The package `clojure-mode-extra-font-locking` provides such additional
font-locking for Clojure built-ins.

As you might imagine one problem with this font-locking approach is that because
it's based on regular expressions you'll get some false positives here and there
(there's no namespace information, and no way for `clojure-mode` to know what
var a symbol resolves to). That's why `clojure-mode`'s font-locking defaults are
conservative and minimalistic.

Precise font-locking requires additional data that can obtained from a running
REPL (that's how CIDER's [dynamic
font-locking](https://docs.cider.mx/cider/config/syntax_highlighting.html)
works) or from static code analysis.

When it comes to non built-in definitions, `clojure-mode` needs to be manually
instructed how to handle the docstrings and highlighting. Here's an example:

``` emacs-lisp
(put '>defn 'clojure-doc-string-elt 2)

(font-lock-add-keywords 'clojure-mode
                        `((,(concat "(\\(?:" clojure--sym-regexp "/\\)?"
                                    "\\(>defn\\)\\>")
                           1 font-lock-keyword-face)))
```

> [!NOTE]
>
> The `clojure-doc-string-elt` attribute is processed by the function `clojure-font-lock-syntactic-face-function`.

## Keybindings

Here's a summary of the keybindings available in `clojure-mode`:

| Keybinding | Command |
| --- | --- |
| `C-c C-a` | `clojure-align` |
| `C-:` | `clojure-toggle-keyword-string` |
| `C-c C-r t` | `clojure-thread` |
| `C-c C-r u` | `clojure-unwind` |
| `C-c C-r f` | `clojure-thread-first-all` |
| `C-c C-r l` | `clojure-thread-last-all` |
| `C-c C-r p` | `clojure-cycle-privacy` |
| `C-c C-r i` | `clojure-cycle-if` |
| `C-c C-r w` | `clojure-cycle-when` |
| `C-c C-r o` | `clojure-cycle-not` |
| `C-c C-r -` | `clojure-toggle-discard` |
| `C-c C-r _` | `clojure-toggle-discard-surrounding-form` |
| `C-c C-r P` | `clojure-promote-fn-literal` |
| `C-c C-r a` | `clojure-add-arity` |
| `C-c C-r k` | `clojure-remove-unused-keys` |
| `C-c C-r (` | `clojure-convert-collection-to-list` |
| `C-c C-r '` | `clojure-convert-collection-to-quoted-list` |
| `C-c C-r {` | `clojure-convert-collection-to-map` |
| `C-c C-r [` | `clojure-convert-collection-to-vector` |
| `C-c C-r #` | `clojure-convert-collection-to-set` |
| `C-c C-r n i` | `clojure-insert-ns-form` |
| `C-c C-r n h` | `clojure-insert-ns-form-at-point` |
| `C-c C-r n u` | `clojure-update-ns` |
| `C-c C-r n s` | `clojure-sort-ns` |
| `C-c C-r n r` | `clojure-rename-ns-alias` |
| `C-c C-r s i` | `clojure-introduce-let` |
| `C-c C-r s m` | `clojure-move-to-let` |
| `C-c C-r s f` | `clojure-let-forward-slurp-sexp` |
| `C-c C-r s b` | `clojure-let-backward-slurp-sexp` |

The refactoring prefix `C-c C-r` is customizable via `clojure-refactor-map-prefix`.

## Refactoring support

The available refactorings were originally created and maintained by the
`clj-refactor.el` team. The ones implemented in Elisp only are gradually migrated
to `clojure-mode`.

### Threading macros related features

`clojure-thread`: Thread another form into the surrounding thread. Both `->>`
and `->` variants are supported.

<img width="512" src="/doc/clojure-thread.gif" alt="Demo of clojure-thread">

`clojure-unwind`: Unwind a threaded expression. Supports both `->>` and `->`.

<img width="512" src="/doc/clojure-unwind.gif" alt="Demo of clojure-unwind">

`clojure-thread-first-all`: Introduce the thread first macro (`->`) and rewrite
the entire form. With a prefix argument do not thread the last form.

<img width="512" src="/doc/clojure-thread-first-all.gif" alt="Demo of clojure-thread-first-all">

`clojure-thread-last-all`: Introduce the thread last macro and rewrite the
entire form. With a prefix argument do not thread the last form.

<img width="512" src="/doc/clojure-thread-last-all.gif" alt="Demo of clojure-thread-last-all">

`clojure-unwind-all`: Fully unwind a threaded expression removing the threading
macro.

<img width="512" src="/doc/clojure-unwind-all.gif" alt="Demo of clojure-unwind-all">

### Cycling things

`clojure-cycle-privacy`: Cycle privacy of `def`s or `defn`s. Use metadata
explicitly with setting `clojure-use-metadata-for-privacy` to `t` for `defn`s
too.

<img width="512" src="/doc/clojure-cycle-privacy.gif" alt="Demo of clojure-cycle-privacy">

`clojure-cycle-not`: Add or remove a `not` form around the current form.

<img width="512" src="/doc/clojure-cycle-not.gif" alt="Demo of clojure-cycle-not">

`clojure-cycle-when`: Find the closest `when` or `when-not` up the syntax tree
and toggle it.

<img width="512" src="/doc/clojure-cycle-when.gif" alt="Demo of clojure-cycle-when">

`clojure-cycle-if`: Find the closest `if` or `if-not` up the syntax tree and
toggle it. Also transpose the `else` and `then` branches, keeping the semantics
the same as before.

<img width="512" src="/doc/clojure-cycle-if.gif" alt="Demo of clojure-cycle-if">

### Toggle discard forms

`clojure-toggle-discard`: Toggle `#_` on the form at point, discarding it at the
reader. With a numeric prefix argument, toggle N `#_` forms at the same point
(e.g. `#_#_` to discard two forms).

`clojure-toggle-discard-surrounding-form`: Toggle `#_` on the surrounding form.
With a numeric prefix argument, go up N levels first. With `C-u`, act on the
top-level form.

`clojure-toggle-discard-defun`: Toggle `#_` on the top-level form at point.

### Promote function literal

`clojure-promote-fn-literal`: Convert a `#(...)` function literal into a
`(fn [...] ...)` form, prompting for argument names.

### Toggle keyword/string

`clojure-toggle-keyword-string`: Convert the keyword or string at point to the
other type (e.g. `:foo` becomes `"foo"` and vice versa).

### Namespace manipulation

`clojure-insert-ns-form`: Insert a namespace form at the beginning of the
buffer, inferred from the file path.

`clojure-insert-ns-form-at-point`: Insert a namespace form at point.

`clojure-update-ns`: Update the namespace name to match the file path. Useful
after renaming a file.

`clojure-sort-ns`: Sort the contents of the `ns` form (e.g. `:require`,
`:import`).

### Convert collection

Convert any given collection at point to list, quoted list, map, vector or set.

### Let expression

`clojure-introduce-let`: Introduce a new `let` form. Put the current form into
its binding form with a name provided by the user as a bound name. If called
with a numeric prefix put the let form Nth level up in the form hierarchy.

<img width="512" src="/doc/clojure-introduce-let.gif" alt="Demo of clojure-introduce-let">

`clojure-move-to-let`: Move the current form to the closest `let`'s binding
form. Replace all occurrences of the form in the body of the let.

<img width="512" src="/doc/clojure-move-to-let.gif" alt="Demo of clojure-move-to-let">

`clojure-let-forward-slurp-sexp`: Slurp the next form after the `let` into the
`let`. Replace all occurrences of the bound forms in the form added to the `let`
form. If called with a prefix argument slurp the next n forms.

<img width="512" src="/doc/clojure-let-forward-slurp-sexp.gif" alt="Demo of clojure-let-forward-slurp-sexp">

`clojure-let-backward-slurp-sexp`: Slurp the form before the `let` into the
`let`. Replace all occurrences of the bound forms in the form added to the `let`
form. If called with a prefix argument slurp the previous n forms.

<img width="512" src="/doc/clojure-let-backward-slurp-sexp.gif" alt="Demo of clojure-let-backward-slurp-sexp">

`paredit-convolute-sexp` is advised to replace occurrences of bound forms with
their bound names when convolute is used on a let form.

### Rename ns alias

`clojure-rename-ns-alias`: Rename an alias inside a namespace declaration,
and all of its usages in the buffer

<img width="512" src="/doc/clojure-rename-ns-alias.gif" alt="Demo of clojure-rename-ns-alias">

If there is an active selected region, only rename usages of aliases within the region,
without affecting the namespace declaration.

<img width="512" src="/doc/clojure-rename-ns-alias-region.gif" alt="Demo of clojure-rename-ns-alias-region">

### Add arity to a function

`clojure-add-arity`: Add a new arity to an existing single-arity or multi-arity function.

<img width="512" src="/doc/clojure-add-arity.gif" alt="Demo of clojure-add-arity">

### Remove unused destructured keys

`clojure-remove-unused-keys`: Remove what the top-level form at point
destructures from maps but doesn't use: names in `:keys`, `:strs` and `:syms`,
`:as` names and names bound to keys, along with their `:or` defaults. That
covers arglists (`defn`, `fn`, `defmethod`, `letfn`, `reify` and the like) and
the bindings of `let`, `loop`, `for`, `doseq` and the like. A map with nothing
left becomes `_`, and one with only its `:as` name left becomes that name.

```clojure
(defn handle [{:keys [id user] :or {user "anon"} :as req}]
  (process id))

;; becomes

(defn handle [{:keys [id]}]
  (process id))
```

A name stays when a symbol with that name appears anywhere in its scope, even
if it's a local that shadows it, and so does one starting with `_`, which marks
it unused on purpose. Positional args and vector destructuring are left alone,
as removing one would change what the others bind.

## Related packages

- [clojure-mode-extra-font-locking][] provides additional font-locking
for built-in methods and macros.  The font-locking is pretty
imprecise, because it doesn't take namespaces into account and it
won't font-lock a function at all possible positions in a sexp, but
if you don't mind its imperfections you can easily enable it:

```el
(require 'clojure-mode-extra-font-locking)
```

The code in `clojure-mode-font-locking` used to be bundled with
`clojure-mode` before version 3.0.

You can also use the code in this package as a basis for extending the
font-locking further (e.g. functions/macros from more
namespaces). Generally you should avoid adding special font-locking
for things that don't have fairly unique names, as this will result in
plenty of incorrect font-locking. CIDER users should avoid this package,
as CIDER does its own dynamic font-locking, which is namespace-aware
and doesn't produce almost any false positives.

- [clj-refactor][] provides additional refactoring support.

- Enabling `CamelCase` support for editing commands (like
`forward-word`, `backward-word`, etc) in `clojure-mode` is quite
useful since we often have to deal with Java class and method
names. The built-in Emacs minor mode `subword-mode` provides such
functionality:

```el
(add-hook 'clojure-mode-hook #'subword-mode)
```

- The use of [paredit][] when editing Clojure (or any other Lisp) code
is highly recommended. It helps ensure the structure of your forms is
not compromised and offers a number of operations that work on code
structure at a higher level than just characters and words. To enable
it for Clojure buffers:

```el
(add-hook 'clojure-mode-hook #'paredit-mode)
```

- [smartparens][] is an excellent
  (newer) alternative to paredit. Many Clojure hackers have adopted it
  recently and you might want to give it a try as well. To enable
  `smartparens` use the following code:

```el
(add-hook 'clojure-mode-hook #'smartparens-strict-mode)
```

- [RainbowDelimiters][] is a
  minor mode which highlights parentheses, brackets, and braces
  according to their depth. Each successive level is highlighted in a
  different color. This makes it easy to spot matching delimiters,
  orient yourself in the code, and tell which statements are at a
  given depth. Assuming you've already installed `RainbowDelimiters` you can
  enable it like this:

```el
(add-hook 'clojure-mode-hook #'rainbow-delimiters-mode)
```

- [aggressive-indent-mode][] automatically adjust the indentation of your code,
while you're writing it. Using it together with `clojure-mode` is highly
recommended. Provided you've already installed `aggressive-indent-mode` you can
enable it like this:

```el
(add-hook 'clojure-mode-hook #'aggressive-indent-mode)
```

Note that it might cause performance issues if you're dealing with large
Clojure source files.

## REPL Interaction

One of the fundamental aspects of Lisps in general, and Clojure in
particular, is the notion of interactive programming - building your
programs by continuously changing the state of the running Lisp
program (as opposed to doing something more traditional like making a
change and re-running the program afterwards to see the changes in
action). To get the most of clojure-mode you'll have to combine it
with some tool which will allow you to interact with your Clojure program
(a.k.a. process/REPL).

A number of options exist for connecting to a
running Clojure process and evaluating code interactively.

### Basic REPL

[inf-clojure][] provides basic interaction with a Clojure REPL process.
It's very similar in nature and supported functionality to `inferior-lisp-mode`
for Common Lisp.

### CIDER

[CIDER][] is a powerful Clojure interactive development environment,
similar to SLIME for Common Lisp.

If you're into Clojure and Emacs you should definitely check it out.

## Tutorials

Tutorials,
targeting Emacs beginners, are available at
[clojure-doc.org](https://clojure-doc.org/articles/tutorials/editors/) and
[Clojure for the Brave and the True](https://www.braveclojure.com/basic-emacs/).
Keep in mind, however, that they might be out-of-date.

## Caveats

`clojure-mode` is a capable tool, but it's certainly not perfect. This section
lists a couple of general design problems/limitations that might affect your
experience negatively.

### General Issues

`clojure-mode` derives a lot of functionality directly from `lisp-mode` (an
Emacs major mode for Common Lisp), which simplified the initial implementation,
but also made it harder to implement certain functionality. Down the road it'd
be nice to fully decouple `clojure-mode` from `lisp-mode`.

See [this ticket](https://github.com/clojure-emacs/clojure-mode/issues/270) for a bit more details.

### Indentation Performance

`clojure-mode`'s indentation engine is a bit slow due to the
[backtracking indentation](#backtracking-contextual-indentation) logic
that walks up the sexp tree for context. You can speed things up
significantly by setting `clojure-use-backtracking-indent` to `nil`,
but this will break the indentation of forms with list-based specs
(`deftype`, `defrecord`, `defprotocol`, `definterface`, `reify`,
`proxy`, `letfn`, `extend-type`, `extend-protocol`, `specify`,
`specify!`). Simple integer and `:defn` specs will continue to work.

See [this ticket](https://github.com/clojure-emacs/clojure-mode/issues/606) for more
details.

### Font-locking Implementation

As mentioned
[above](https://github.com/clojure-emacs/clojure-mode#font-locking), the
font-locking is implemented in terms of regular expressions which makes it both
slow and inaccurate.

## Changelog

An extensive changelog is available in [CHANGELOG.md](CHANGELOG.md).

## License

Copyright © 2007-2026 Jeffrey Chu, Lennart Staflin, Phil Hagelberg, Bozhidar
Batsov, Artur Malabarba, Magnar Sveen and [contributors][].

Distributed under the GNU General Public License; type <kbd>C-h C-c</kbd> to view it.

[badge-license]: https://img.shields.io/badge/license-GPL_3-green.svg
[melpa-badge]: https://melpa.org/packages/clojure-mode-badge.svg
[melpa-stable-badge]: https://stable.melpa.org/packages/clojure-mode-badge.svg
[melpa-package]: https://melpa.org/#/clojure-mode
[melpa-stable-package]: https://stable.melpa.org/#/clojure-mode
[COPYING]: https://www.gnu.org/copyleft/gpl.html
[CIDER]: https://github.com/clojure-emacs/cider
[cider-nrepl]: https://github.com/clojure-emacs/cider-nrepl
[inf-clojure]: https://github.com/clojure-emacs/inf-clojure
[contributors]: https://github.com/clojure-emacs/clojure-mode/contributors
[melpa]: https://melpa.org
[melpa stable]: https://stable.melpa.org
[clojure-mode-extra-font-locking]: https://github.com/clojure-emacs/clojure-mode/blob/master/clojure-mode-extra-font-locking.el
[clj-refactor]: https://github.com/clojure-emacs/clj-refactor.el
[paredit]: https://mumble.net/~campbell/emacs/paredit.html
[smartparens]: https://github.com/Fuco1/smartparens
[RainbowDelimiters]: https://github.com/Fanael/rainbow-delimiters
[aggressive-indent-mode]: https://github.com/Malabarba/aggressive-indent-mode
