A type in an `open struct` can refer to a module bound by another
`open struct` nested in it. See #1545. The `open struct` items are not
exported, so `u` shows how the type is expanded.

  $ ocamlc -c -bin-annot a.ml
  $ odoc compile a.cmt
  $ odoc link a.odoc
  $ odoc html-generate -o html a.odocl
  $ odoc markdown-generate -o markdown a.odocl
  $ cat markdown/A.md
  
  # Module `A`
  
  ```ocaml
  type 'x u = int
  ```
