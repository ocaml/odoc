In roff, a line starting with a dot or an apostrophe is a control line, so
text that starts a line in the generated manpage needs to be escaped.
Otherwise the line is dropped when rendering.

  $ ocamlc -c -bin-annot test.mli
  $ odoc compile --package test test.cmti
  $ odoc link test.odoc
  $ odoc man-generate test.odocl -o man

Render the manpage to plain text. The header, the footer, the blank lines and
the indentation depend on the groff version, so they are left out. Links are
rendered without their URL, since only some systems show it by default. All the
lines starting with a dot or an apostrophe should be there.

  $ groff -man -Tascii -P-cbou -rLL=78n -rHY=0 -rU1 -dAD=l man/test/Test.3o > rendered.txt
  $ sed -n '/^Name/,/^Odoc/p' rendered.txt | grep -v -e '^Odoc' -e '^ *$' | sed 's/^ *//'
  Name
  test.Test
  Synopsis
  Module Test
  .example starts with a dot.
  ... starts with several dots.
  'quoted' starts with an apostrophe.
  This sentence has a link . This sentence comes after it.
  .verbatim line starting with a dot
  'verbatim line starting with an apostrophe
  Documentation
  type 'a t
  'a t is documented by a comment starting with an apostrophe.
