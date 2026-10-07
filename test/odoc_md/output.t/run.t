[odoc-md -o] writes the page to the given path. Matching [odoc compile],
the page is named after the output file, and its parent comes from
[--parent-id]: [-o custom/page-other.odoc] produces a page [other] under
[pkg]. A page [readme] (named after the input) or a parent [custom] (taken
from the [-o] path) would be wrong.

  $ cat readme.md
  # Readme
  
  Hello.
  $ odoc-md --parent-id pkg -o custom/page-other.odoc readme.md
  $ ls custom
  page-other.odoc
  $ odoc_print custom/page-other.odoc | jq -c ".name"
  {"`LeafPage":[{"Some":{"`Page":["None","pkg"]}},"other"]}

A page's .odoc file requires the [page-] prefix, so [odoc-md] should reject
a [-o] filename without it:

  $ odoc-md --parent-id pkg -o custom/readme.odoc readme.md
  The name of the .odoc file given with -o must start with 'page-'.
  [1]
  $ ls custom
  page-other.odoc

With neither [-o] nor [--output-dir], [odoc-md] should fail with an error.

  $ odoc-md --parent-id pkg readme.md
  Either -o or --output-dir must be given.
  [1]

An input filename may have no extension (e.g. [README]). With [-o], the
page should be named after the [-o] file; with [--output-dir], it should be
named after the input ([README]).

  $ cp readme.md README
  $ odoc-md --parent-id pkg -o custom/page-noext.odoc README
  $ odoc-md --parent-id pkg --output-dir out README
  $ ls custom out/pkg
  custom:
  page-noext.odoc
  page-other.odoc
  
  out/pkg:
  page-README.odoc
