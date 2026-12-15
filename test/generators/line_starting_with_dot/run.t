Show rendering issues on manpages. Paragraphs starting with a dot get skipped
in the output.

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

Compile the module:

  $ ocamlc -c -o doc.cmo doc.mli -bin-annot -I .
  $ odoc compile -I . doc.cmti
  $ odoc link -I . doc.odoc

Create the manpage:

  $ odoc man-generate -o man doc.odocl

Set up the man directory structure properly:

  $ mkdir man/man3o
  $ mv man/Doc.3o man/man3o/
  $ # gzip man/man3o/Doc.3o
  $ # has to be absolute for macOS
  $ export MANPATH=$(pwd)/man

Figure out the man command. Ubuntu sometimes moves `man` to `man.REAL` if the
system is minimized which replaces man with a shell script that errors out.

  $ if command -v man.REAL > /dev/null; then
  >   MAN=$(command -v man.REAL)
  > else
  >   MAN=$(command -v man)
  > fi

Render the manpage to plaintext:

  $ export MANWIDTH=255
  $ export MANPAGER=cat
  $ $MAN -M $MANPATH 3o Doc 2> /dev/null | sed -e :a -e "s/.\{0,1\}$(printf "\b")//;ta" | awk '{ gsub (/[ ]+/, " ", $0); gsub(/^[ ]*/, "", $0); print }' | awk 'BEGIN {RS=""}{gsub(/\n+/,"\n",$0); print $0}'
  Doc(3) OCaml Library Doc(3)
  Name
  Doc
  Synopsis
  Module Doc
  Documentation
  1 Bug showcase
  Starting a line with one or more dots '.' breaks rendering in manpages.
  separator
  end
  Odoc Doc(3)
