let die s =
  prerr_endline s;
  exit 1

let html_target_rule path =
  [
    "odoc";
    "html-generate";
    "--indent";
    "--flat";
    "--extra-suffix";
    "gen";
    "-o";
    ".";
    Gen_rules_lib.Dune.arg_dep path;
  ]

let latex_target_rule path =
  [
    "odoc";
    "latex-generate";
    "-o";
    ".";
    "--extra-suffix";
    "gen";
    Gen_rules_lib.Dune.arg_dep path;
  ]

let man_target_rule path =
  [
    "odoc";
    "man-generate";
    "-o";
    ".";
    "--extra-suffix";
    "gen";
    Gen_rules_lib.Dune.arg_dep path;
  ]

let markdown_target_rule path =
  [
    "odoc";
    "markdown-generate";
    "-o";
    ".";
    "--extra-suffix";
    "gen";
    Gen_rules_lib.Dune.arg_dep path;
  ]

(** Returns filenames, not paths. *)
let read_files_from_dir dir =
  let arr = Sys.readdir (Fpath.to_string dir) in
  Array.sort String.compare arr;
  Array.to_list arr

let constraints =
  let open Gen_rules_lib in
  [
    ("ocamlary.mli", Min "4.14");
    ("recent.mli", Min "5.4");
    ("labels.mli", Min "4.09");
    ("recent_impl.ml", MinExcludingOxCaml "4.09");
    ("bugs_pre_410.ml", Before "4.10");
    ("module_type_subst.mli", Min "4.13");
    ("functor_ml.ml", Min "4.14");
    ("ocaml_55.mli", Min "5.5");
    ("ocaml_56.mli", Min "5.6");
    ("oxcaml.mli", OxCaml);
    ("oxcaml_impl.ml", OxCaml);
    ("annotations.mli", Or (Min "5.4", OxCaml));
    ("annotations_impl.ml", Or (Min "5.4", OxCaml));
    ("annotations_unsupported.mli", BeforeExcludingOxCaml "5.4");
  ]

let test_cases_dir = Fpath.v "cases"

(** Make a test cases or return the empty list if the given file should be
    ignored. Might abort the program with an error. *)
let make_test_case case_name =
  let input = Fpath.( / ) test_cases_dir case_name in
  let mk odoc_prefix cmt_suffix =
    let base_out_path = Fpath.v (odoc_prefix ^ case_name) in
    let cmt =
      match cmt_suffix with
      | Some suf -> Some (Fpath.set_ext suf base_out_path)
      | None -> None
    in
    let odoc = Fpath.set_ext ".odoc" base_out_path in
    let odocl = Fpath.set_ext ".odocl" base_out_path in
    let enabledif = List.assoc_opt case_name constraints in
    { Gen_rules_lib.input; cmt; odoc; odocl; enabledif }
  in
  match Fpath.get_ext input with
  | ".ml" -> [ mk "" (Some ".cmt") ]
  | ".mli" -> [ mk "" (Some ".cmti") ]
  | ".mld" -> [ mk "page-" None ]
  (* Dune creates directories starting with a dot, which result in an empty
     extension with Fpath. Also, there's [.ocamlformat]. *)
  | "" -> []
  | ext ->
      die
        (Format.asprintf
           "Don't know what to do with %a because of unrecognized %s extension."
           Fpath.pp input ext)

let read_test_cases () =
  read_files_from_dir test_cases_dir |> List.map make_test_case |> List.concat

type backends = Html | Latex | Man | Markdown

let backend_to_rule = function
  | Html -> (html_target_rule, Fpath.v "html", Some "--flat")
  | Latex -> (latex_target_rule, Fpath.v "latex", None)
  | Man -> (man_target_rule, Fpath.v "man", None)
  | Markdown -> (markdown_target_rule, Fpath.v "markdown", None)

(** A list of tests that only need to be rendered on some backends. *)
let exceptions : (string * backends list) list =
  [ ("line_starting_with_dot.mli", [ Man ]) ]

let () =
  let cases =
    read_test_cases ()
    |> List.map (fun case ->
        let case_name = Fpath.basename case.Gen_rules_lib.input in
        let backends =
          List.assoc_opt case_name exceptions
          |> Option.value ~default:[ Html; Latex; Man; Markdown ]
        in
        (case, List.map backend_to_rule backends))
  in
  let stanzas = Gen_rules_lib.gen_rule cases in
  List.iter (Sexplib0.Sexp.pp Format.std_formatter) stanzas
