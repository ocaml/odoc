Alerts attached to types and classes are shown in the docs. See #1230.

  $ ocamlc -c -bin-annot test.mli
  $ odoc compile test.cmti
  $ odoc link test.odoc
  $ odoc markdown-generate -o markdown test.odocl
  $ cat markdown/Test.md
  
  # Module `Test`
  
  ```ocaml
  type a
  ```
  deprecated a is deprecated
  ```ocaml
  type b = int
  ```
  deprecated b is deprecated
  ```ocaml
  class c : object ... end
  ```
  ```ocaml
  class type  d = object ... end
  ```
  $ cat markdown/Test-class-c.md
  
  # Class `Test.c`
  
  deprecated c is deprecated
  $ cat markdown/Test-class-type-d.md
  
  # Class type `Test.d`
  
  deprecated d is deprecated

The same for an implementation:

  $ ocamlc -c -bin-annot impl.ml
  $ odoc compile impl.cmt
  $ odoc link impl.odoc
  $ odoc markdown-generate -o markdown impl.odocl
  $ cat markdown/Impl.md
  
  # Module `Impl`
  
  ```ocaml
  type a
  ```
  deprecated a is deprecated
  ```ocaml
  class c : object ... end
  ```
  $ cat markdown/Impl-class-c.md
  
  # Class `Impl.c`
  
  deprecated c is deprecated
