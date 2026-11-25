Scannable axis annotations, like [non_pointer], can follow any kind.

  $ ocamlc -c -bin-annot a.mli
  $ odoc compile a.cmti
  $ odoc link a.odoc
  $ odoc markdown-generate -o md a.odocl
  $ cat md/A.md
  # Module `A`
  
  ```ocaml
  kind_ k = value mod portable
  ```
  
  ```ocaml
  type t1 : value non_pointer
  ```
  
  ```ocaml
  type t2 : k non_pointer
  ```
  
  ```ocaml
  type t3 : (value mod portable) non_pointer
  ```
  
  ```ocaml
  type t4 : any non_null separable
  ```
  
  ```ocaml
  type h1 : (value mod contended) non_pointer
  ```
  
  ```ocaml
  type h2 : value_or_null non_null
  ```

The same declarations, read from the [.cmi]:

  $ rm a.cmti a.odoc a.odocl
  $ odoc compile a.cmi
  $ odoc link a.odoc
  $ odoc markdown-generate -o md a.odocl
  $ cat md/A.md
  # Module `A`
  
  ```ocaml
  kind_ k = value mod portable
  ```
  
  ```ocaml
  type t1 : value non_pointer
  ```
  
  ```ocaml
  type t2 : (value non_pointer) mod portable
  ```
  
  ```ocaml
  type t3 : (value non_pointer) mod portable
  ```
  
  ```ocaml
  type t4 : any separable non_null
  ```
  
  ```ocaml
  type h1 : (value non_pointer) mod contended
  ```
  
  ```ocaml
  type h2 : value_maybe_separable
  ```
