Show rendering issues on manpages.

  $ cat > doc.mli <<EOF
  > (**
  >     {1 Bug showcase}
  > 
  >     Starting a line with one or more dots '.' breaks rendering in manpages.
  > 
  >     .example (line not rendered at all)
  > 
  >     separator
  > 
  >     ... other example with several dots (not rendered either)
  > 
  >     end
  > 
  > *)
  > EOF

  $ ocamlc -c -o doc.cmo doc.mli -bin-annot -I .
  $ odoc compile -I . doc.cmti
  $ odoc link -I . doc.odoc
  $ odoc man-generate -o man doc.odocl
  $ man -l man/Doc.3o 2> /dev/null
  
  Doc(3)                                                                                                                           OCaml Library                                                                                                                           Doc(3)
  
  Name
       Doc
  
  Synopsis
    Module Doc
  
  Documentation
     1 Bug showcase
  
       Starting a line with one or more dots '.' breaks rendering in manpages.
  
       separator
  
       end
  
  Odoc                                                                                                                                                                                                                                                                     Doc(3)
