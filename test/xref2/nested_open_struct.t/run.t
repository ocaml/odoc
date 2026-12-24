A type in an `open struct` can refer to a module bound by another
`open struct` nested in it. See #1545.

Loading the implementation fails with an assertion:

  $ ocamlc -c -bin-annot a.ml
  $ odoc compile a.cmt 2>&1 | head -1
  odoc: internal error, uncaught exception:
