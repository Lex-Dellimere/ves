# Editor files for Ves

`tree-sitter-ves` holds the tree-sitter grammar with its queries, `emacs` a major mode that uses it,
and `vscode` a TextMate grammar with the language settings. `words.lisp` writes the word tables of
all three from `ves/source/words.ves`.

## Emacs 30

```
(add-to-list 'load-path "<this folder>/emacs")
(require 'ves-mode)
```

Run `M-x ves-mode-build-grammar` once. It compiles the grammar with `cc`. `hs-minor-mode` folds each
pair of braces.

## VS Code

Link or copy `vscode` to `~/.vscode/extensions/ves`.

## Other editors

The parser is in `tree-sitter-ves/src` and needs `parser.c` and `scanner.c`. The indent query uses the
capture names of nvim-treesitter.

## Changes

`sbcl --script editors/words.lisp` writes the word tables again after a change to the words of the
compiler. `sbcl --script editors/check.lisp` runs every check, and `--help` lists its options. Both
need cl-ppcre and com.inuoe.jzon from Quicklisp.
`sbcl --script editors/tree-sitter-ves/generate.lisp` makes the parser again after a change to
`grammar.js`. Set `TREE_SITTER` to a tree-sitter 0.25 command first.
