A reference to a page with no text uses the title of the page, its [{0 ...}]
heading, as text. A page with no title keeps its name, and an explicit text
is kept.

  $ cat refs.mld
  {0 References}
  
  {!page-titled}
  
  {!page-untitled}
  
  {{!page-titled}explicit text}
  
  {!titled}

  $ odoc compile titled.mld
  $ odoc compile untitled.mld
  $ odoc compile refs.mld
  $ odoc link -I . page-refs.odoc

The text of each reference after linking:

  $ odoc_print page-refs.odocl | jq -c '.. | .["`Reference"]? | select(.) | .[1]'
  [{"`Word":"Some Title"}]
  []
  [{"`Word":"explicit text"}]
  [{"`Word":"Some Title"}]

  $ odoc html-generate -o html page-refs.odocl
  $ grep -o '<a href="\(un\)\?titled\.html"[^>]*>\(<code>\)\?[^<]*\(</code>\)\?</a>' html/refs.html
  <a href="titled.html" title="titled">Some Title</a>
  <a href="untitled.html"><code>untitled</code></a>
  <a href="titled.html" title="titled">explicit text</a>
  <a href="titled.html" title="titled">Some Title</a>
