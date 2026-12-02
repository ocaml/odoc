  $ ocamlc -c -bin-annot unit.ml

  $ odoc compile --output-dir _odoc/ --parent-id pkg/dir1 dir1/my_page.mld
  $ odoc compile --output-dir _odoc/ --parent-id pkg/dir1 dir1/index.mld
  $ odoc compile --output-dir _odoc/ --parent-id pkg file.mld
  $ odoc compile --output-dir _odoc/ --parent-id pkg index.mld
  $ odoc compile --output-dir _odoc/ --parent-id pkg/libname unit.cmt

Passing -o overrides the output path computed from --parent-id and
--output-dir. The parent id is still used for the identifier:

  $ odoc compile --output-dir _odoc/ --parent-id pkg -o custom/page-renamed.odoc file.mld
  $ ls custom
  page-renamed.odoc
  $ odoc_print custom/page-renamed.odoc | jq ".name"
  {
    "`LeafPage": [
      {
        "Some": {
          "`Page": [
            "None",
            "pkg"
          ]
        }
      },
      "renamed"
    ]
  }

--output-dir is not required when -o is passed. The module's identifier
should still be [Unit] below [pkg/libname]; any other parent would be wrong:

  $ odoc compile --parent-id pkg/libname -o custom/unit.odoc unit.cmt
  $ ls custom
  page-renamed.odoc
  unit.odoc
  $ odoc_print custom/unit.odoc | jq -c ".id"
  {"`Root":[{"Some":{"`Page":[{"Some":{"`Page":["None","pkg"]}},"libname"]}},"Unit"]}

compile-impl also honours -o, writing to the given path instead of the one
computed from --parent-id and --output-dir. An implementation's identifier
is its source page, so it should be [unit.ml] below [pkg/src], from
--source-id; a page named after the -o file would be wrong:

  $ odoc compile-impl --parent-id pkg/libname --source-id pkg/src/unit.ml -o custom/impl-unit.odoc unit.cmt
  $ ls custom
  impl-unit.odoc
  page-renamed.odoc
  unit.odoc
  $ odoc_print custom/impl-unit.odoc | jq -c ".id"
  {"Some":{"`SourcePage":[{"`Page":[{"Some":{"`Page":["None","pkg"]}},"src"]},"unit.ml"]}}

An implementation's .odoc file is saved with the prefix [impl-]. So
compile-impl should reject a name given with -o that lacks it, as the file
would not be where -o says:

  $ odoc compile-impl --parent-id pkg/libname --source-id pkg/src/unit.ml -o custom/unit-impl.odoc unit.cmt
  ERROR: the name of the .odoc file produced from a .cmt must start with 'impl-'
  [1]
  $ ls custom
  impl-unit.odoc
  page-renamed.odoc
  unit.odoc

compile-asset also takes -o:

  $ odoc compile-asset --parent-id pkg --name img.png -o custom/asset-img.png.odoc
  $ ls custom
  asset-img.png.odoc
  impl-unit.odoc
  page-renamed.odoc
  unit.odoc

An asset's .odoc file is saved with the prefix [asset-], so compile-asset
should reject a -o filename that lacks it:

  $ odoc compile-asset --parent-id pkg --name img.png -o custom/img.odoc
  ERROR: the name of the .odoc file produced for an asset must start with 'asset-'
  [1]
  $ ls custom
  asset-img.png.odoc
  impl-unit.odoc
  page-renamed.odoc
  unit.odoc

Either -o or --output-dir must be passed with --parent-id:

  $ odoc compile --parent-id pkg file.mld
  --output-dir or -o is required when passing --parent-id.
  [2]

  $ odoc link _odoc/pkg/page-file.odoc 2>&1 >/dev/null | grep 'Failure'
  [1]
  $ odoc link -P pkg:_odoc/pkg/ _odoc/pkg/page-file.odoc

Testing the collision detection:

Same directory used twice
  $ odoc link -P pkg:_odoc/pkg -P pkg2:_odoc/pkg _odoc/pkg/page-file.odoc
  ERROR: Paths given to all -P options must be disjoint
  [1]

# Two directories given relatively
 Right input:
  $ mkdir _odoc/pkg2
  $ odoc link -P pkg:_odoc/pkg/ -P pkg2:_odoc/pkg2/ _odoc/pkg/page-file.odoc
 Wrong input:
  $ odoc link -P pkg:_odoc/pkg -P pkg2:_odoc/pkg _odoc/pkg/page-file.odoc
  ERROR: Paths given to all -P options must be disjoint
  [1]

# Two directories given relatively with -L
 Right input:
  $ mkdir _odoc/mylib
  $ odoc link -P pkg:_odoc/pkg/ -L mylib:_odoc/mylib/ _odoc/pkg/page-file.odoc
 Also right input (-L does not exclude its content from -P roots):
  $ odoc link -P pkg:_odoc/pkg -L pkg2:_odoc/pkg _odoc/pkg/page-file.odoc

# One directory given relatively, the other absolutely
 Right input
  $ odoc link -P pkg:_odoc/pkg/ -P pkg2:$PWD/_odoc/pkg2 _odoc/pkg/page-file.odoc
 Wrong input
  $ odoc link -P pkg:_odoc/pkg/ -P pkg2:$PWD/_odoc/pkg _odoc/pkg/page-file.odoc
  ERROR: Paths given to all -P options must be disjoint
  [1]

# Two directories given absolutely
 Right input
  $ odoc link -P pkg:$PWD/_odoc/pkg/ -P pkg2:$PWD/_odoc/pkg2 _odoc/pkg/page-file.odoc
 Wrong input
  $ odoc link -P pkg:$PWD/_odoc/pkg/ -P pkg2:$PWD/_odoc/pkg _odoc/pkg/page-file.odoc
  ERROR: Paths given to all -P options must be disjoint
  [1]

# With a bit of relative faff
 Right input:
  $ odoc link -P pkg:_odoc/../_odoc/pkg/ -P pkg2:_odoc/../_odoc/pkg2 _odoc/pkg/page-file.odoc
 Wrong input:
  $ odoc link -P pkg:_odoc/../_odoc/pkg/ -P pkg2:_odoc/../_odoc/pkg _odoc/pkg/page-file.odoc
  ERROR: Paths given to all -P options must be disjoint
  [1]

Testing detection of package:
 Can detect:
  $ odoc link -P pkg:_odoc/pkg/ _odoc/pkg/page-file.odoc

Testing missing file:
  $ rm _odoc/pkg/dir1/page-my_page.odoc*
  $ odoc link -P pkg:_odoc/pkg/ _odoc/pkg/page-file.odoc
  File "file.mld", line 3, characters 0-20:
  Warning: Failed to resolve reference /pkg/dir1/my_page Path '/pkg/dir1/my_page' not found

Module lists accept path references naming the library root, which lets a
generated page pick a module unambiguously when several libraries in scope
provide a module of the same name:

  $ cat > modules.mld << EOF
  > {0 Modules}
  > {!modules: /libname/Unit}
  > EOF
  $ odoc compile --output-dir _odoc/ --parent-id pkg modules.mld
  $ odoc link -P pkg:_odoc/pkg/ -L libname:_odoc/pkg/libname/ _odoc/pkg/page-modules.odoc
  $ odoc_print _odoc/pkg/page-modules.odocl | jq -c '.. | .["`Modules"]? | select(.) | .[] | .[0]'
  {"`Resolved":{"`Identifier":{"`Root":[{"Some":{"`Page":[{"Some":{"`Page":["None","pkg"]}},"libname"]}},"Unit"]}}}
