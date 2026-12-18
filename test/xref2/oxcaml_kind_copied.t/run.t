The compiler copies kind annotations, as written, into the signatures it
computes. In [module type of F (Arg)], [X.sk] was written in [F], where [X] is
the functor parameter.

  $ ocamlc -c -bin-annot a.mli
  $ odoc compile a.cmti
  $ odoc link a.odoc
  $ odoc html-generate -o html a.odocl
  $ odoc markdown-generate -o md a.odocl

The loader resolves [X.sk] where it reads it, in [App], where [X] is the
unrelated top-level module, and links to it (BROKEN):

  $ cat md/A-App.md
  
  # Module `A.App`
  
  ```ocaml
  type t : X.sk = F(Arg).t
  ```
  $ grep -o '<a href="[^"]*">[^<]*</a>' html/A/App/index.html | grep -v 'class="anchor"'
  <a href="../index.html">Up</a>
  <a href="../../index.html">Index</a>
  <a href="../index.html">A</a>
  <a href="../X/index.html#kind-sk">X.sk</a>
  <a href="../F/index.html#type-t">F(Arg).t</a>

In [S with type t = int], the constraint carries the annotation [sk] of [t] as
written in [S]. The constraint cannot change the kind, so [t] keeps the kind
of its declaration, which links to [T]'s own copy of [sk]:

  $ cat md/A-module-type-T.md
  
  # Module type `A.T`
  
  ```ocaml
  kind_ sk = value mod portable
  ```
  ```ocaml
  type t : sk = int
  ```
  $ grep -o '<a href="[^"]*">[^<]*</a>' html/A/module-type-T/index.html | grep -v 'class="anchor"'
  <a href="../index.html">Up</a>
  <a href="../../index.html">Index</a>
  <a href="../index.html">A</a>
  <a href="#kind-sk">sk</a>

An annotation written where it is read is resolved in scope:

  $ grep 'id :' md/A.md
  val id : ('a : X.sk). 'a -> 'a
  $ grep -o '<a href="[^"]*">X.sk</a>' html/A/index.html
  <a href="X/index.html#kind-sk">X.sk</a>
