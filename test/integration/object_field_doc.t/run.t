Comments on the methods of an object type are shown. See #845.

  $ ocamlc -c -bin-annot test.mli
  $ odoc compile test.cmti
  $ odoc link test.odoc
  $ odoc markdown-generate -o markdown test.odocl
  $ cat markdown/Test.md
  
  # Module `Test`
  
  ```ocaml
  type a = int
  ```
  ```ocaml
  type t = <
    foo : int; (* The foo method. *)
    bar : float;
    baz : a; (* Refers to a. *)
  >
  ```
  ```ocaml
  type v = < y : int >
  ```
  $ odoc html-generate --indent -o html test.odocl
  $ cat html/Test/index.html
  <!DOCTYPE html>
  <html xmlns="http://www.w3.org/1999/xhtml">
   <head><title>Test (Test)</title><meta charset="utf-8"/>
    <link rel="stylesheet" href="../odoc.css"/>
    <meta name="generator" content="odoc %%VERSION%%"/>
    <meta name="viewport" content="width=device-width,initial-scale=1.0"/>
    <script src="../highlight.pack.js"></script>
    <script>hljs.initHighlightingOnLoad();</script>
   </head>
   <body class="odoc">
    <nav class="odoc-nav"><a href="../index.html">Up</a> – 
     <a href="../index.html">Index</a> &#x00BB; Test
    </nav>
    <header class="odoc-preamble">
     <h1>Module <code><span>Test</span></code></h1>
    </header>
    <div class="odoc-content">
     <div class="odoc-spec">
      <div class="spec type anchored" id="type-a">
       <a href="#type-a" class="anchor"></a>
       <code><span><span class="keyword">type</span> a</span>
        <span> = int</span>
       </code>
      </div>
     </div>
     <div class="odoc-spec">
      <div class="spec type anchored" id="type-t">
       <a href="#type-t" class="anchor"></a>
       <code><span><span class="keyword">type</span> t</span><span> = </span>
        <span>&lt;</span>
       </code>
       <ol>
        <li class="def method"><code><span>foo : int;</span></code>
         <div class="def-doc"><span class="comment-delim">(*</span>
          <p>The foo method.</p><span class="comment-delim">*)</span>
         </div>
        </li><li class="def method"><code><span>bar : float;</span></code></li>
        <li class="def method">
         <code><span>baz : <a href="#type-a">a</a>;</span></code>
         <div class="def-doc"><span class="comment-delim">(*</span>
          <p>Refers to <a href="#type-a"><code>a</code></a>.</p>
          <span class="comment-delim">*)</span>
         </div>
        </li>
       </ol><code><span>&gt;</span></code>
      </div>
     </div>
     <div class="odoc-spec">
      <div class="spec type anchored" id="type-v">
       <a href="#type-v" class="anchor"></a>
       <code><span><span class="keyword">type</span> v</span>
        <span> = <span>&lt; y : int &gt;</span></span>
       </code>
      </div>
     </div>
    </div>
   </body>
  </html>
