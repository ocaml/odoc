Only the predefined kinds are built in. The loader does not see into [open M],
so it cannot find [mk] (KNOWN LIMITATION):

  $ ocamlc -c -bin-annot a.mli
  $ odoc compile a.cmti
  $ odoc link a.odoc
  $ odoc markdown-generate -o md a.odocl
  $ cat md/A.md
  # Module `A`
  
  ```ocaml
  module M : sig ... end
  ```
  
  ```ocaml
  type o : mk
  ```
  
  ```ocaml
  type b : immediate
  ```

[mk] is kept as written, without a link, and without a warning.
Only [immediate] is built in:

  $ odoc_print a.odocl | jq -c '.content.Module.items[] | select(.Type) | {(.Type[1].id."`Type"[1]): .Type[1].equation.kind}'
  {"o":{"Unresolved":"mk"}}
  {"b":{"Abbreviation":{"`Resolved":{"`CoreKind":"immediate"}}}}
