Rendering of inline and block markup by the markdown backend.

  $ gen () {
  >   odoc compile --package test "$1.mld" &&
  >   odoc link "page-$1.odoc" &&
  >   odoc markdown-generate "page-$1.odocl" -o markdown &&
  >   cat "markdown/test/$1.md"
  > }

Code spans whose content contains backticks use a longer delimiter, and are
padded with a space when the content starts or ends with a backtick.

  $ cat > code_spans.mld <<'MLD'
  > {0 Code spans}
  > Polymorphic variant: [`Partial].
  > Labelled argument: [~consume:`All].
  > Character literal: ['`'].
  > Double backtick: [a``b].
  > Both: [``a`b].
  > Plain: [plain].
  > MLD
  $ gen code_spans
  # Code spans
  
  Polymorphic variant: `` `Partial ``. Labelled argument: ``~consume:`All``. Character literal: ``'`'``. Double backtick: `a``b`. Both: ``` ``a`b ```. Plain: `plain`.

Characters that could start a block are escaped only at the start of a line.

  $ cat > escaping.mld <<'MLD'
  > {0 Escaping}
  > Operators: a + b, a - b, a = b, 1. 2) and x_y.
  > 
  > Separate words: {e a} + {e b} - c = d.
  > 
  > After code: [x] + y, [n + 1]-th, [x]=y, {e a}+b, {e a}_b.
  > 
  > = at the start of a paragraph.
  > 
  > 1. at the start of a paragraph.
  > MLD
  $ gen escaping
  # Escaping
  
  Operators: a + b, a - b, a = b, 1. 2) and x\_y.
  
  Separate words: *a* + *b* - c = d.
  
  After code: `x` + y, `n + 1`-th, `x`=y, *a*+b, *a*\_b.
  
  \= at the start of a paragraph.
  
  1\. at the start of a paragraph.

Blocks are separated by exactly one blank line, including after a code block
and before a heading. The page starts with its first block and ends with a
newline.

  $ cat > spacing.mld <<'MLD'
  > {0 Spacing}
  > First paragraph.
  > {[let x = 1]}
  > Paragraph after code.
  > {1 Heading after a paragraph}
  > {[let y = 2]}
  > {[let z = 3]}
  > {ul {li item
  > 
  > second paragraph of the item
  > }}
  > {table {tr {td cell}}}
  > Last paragraph.
  > MLD
  $ gen spacing
  # Spacing
  
  First paragraph.
  
  ```ocaml
  let x = 1
  ```
  
  Paragraph after code.
  
  ## Heading after a paragraph
  
  ```ocaml
  let y = 2
  ```
  
  ```ocaml
  let z = 3
  ```
  
  - item
  
    second paragraph of the item
  
  | --- |
  | cell |
  
  Last paragraph.
