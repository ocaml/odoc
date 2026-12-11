In a signature, [include functor] applies the functor to the signature
before it. A kind used through the functor parameter links to the
abbreviation the signature declares:

  $ ocamlc -c -bin-annot a.mli
  $ odoc compile a.cmti
  $ odoc link a.odoc
  $ odoc html-generate -o html a.odocl
  $ odoc markdown-generate -o md a.odocl

With a functor, included through [module type of]:

  $ grep inherited md/A-Of_functor.md
  type inherited : k
  $ grep -o '<a href="[^"]*">[^<]*</a>' html/A/Of_functor/index.html | grep -v 'class="anchor"'
  <a href="../index.html">Up</a>
  <a href="../../index.html">Index</a>
  <a href="../index.html">A</a>
  <a href="Make/index.html">Make</a>
  <a href="Make/argument-1-T/index.html">T</a>
  <a href="Make/index.html">Make</a>
  <a href="#kind-k">k</a>

With a functor module type:

  $ grep inherited md/A-Of_module_type.md
  type inherited : k
  $ grep -o '<a href="[^"]*">[^<]*</a>' html/A/Of_module_type/index.html | grep -v 'class="anchor"'
  <a href="../index.html">Up</a>
  <a href="../../index.html">Index</a>
  <a href="../index.html">A</a>
  <a href="module-type-Make/index.html">Make</a>
  <a href="module-type-Make/argument-1-X/index.html">X</a>
  <a href="module-type-Make/index.html">Make</a>
  <a href="#kind-k">k</a>
