A type in an `open struct` can refer to a module bound by another
`open struct` nested in it. See #1545.

  $ ocamlc -c -bin-annot a.ml
  $ odoc compile a.cmt
  $ odoc link a.odoc
  $ odoc html-generate -o html a.odocl
