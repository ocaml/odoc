(* This exe will compile a markdown file, outputting a compiled `page-x.odoc` file.
   This is tightly coupled with the internal representation of odoc files and thus needs
   to be run with the exact same version of odoc that it is compiled with. *)

open Odoc_model

let parse id input_s =
  let location =
    Lexing.{ pos_fname = input_s; pos_lnum = 1; pos_cnum = 0; pos_bol = 0 }
  in
  let str = In_channel.(with_open_bin input_s input_all) in
  let content, parser_warnings =
    Doc_of_md.parse_comment ~location ~text:str ()
  in
  let (content, ()), semantics_warnings =
    Semantics.ast_to_comment ~internal_tags:Expect_none ~tags_allowed:false
      ~parent_of_sections:(id :> Paths.Identifier.LabelParent.t)
      content []
    |> Error.unpack_warnings
  in
  (content, List.map Error.t_of_parser_t parser_warnings @ semantics_warnings)

let mk_page input_s id elements =
  (* Construct the output file representation *)
  let zero_heading = Comment.find_zero_heading elements in
  let frontmatter = Frontmatter.empty in
  let digest = Digest.file input_s in
  let root =
    let file = Root.Odoc_file.create_page input_s zero_heading frontmatter in
    { Root.id = (id :> Paths.Identifier.OdocId.t); file; digest }
  in
  let children = [] in
  {
    Lang.Page.name = id;
    root;
    children;
    content = { elements; warnings_tag = None };
    digest;
    linked = false;
    frontmatter;
  }

let run input_s parent_id_opt odoc_dir output_file =
  let output =
    (* Input files may have no extension (e.g. [README]). *)
    let fname () =
      "page-"
      ^ (Filename.basename input_s |> Filename.remove_extension)
      ^ ".odoc"
    in
    match (output_file, odoc_dir) with
    | Some f, _ ->
        if String.starts_with ~prefix:"page-" (Filename.basename f) then
          Ok (Fpath.v f)
        else
          Error
            (`Msg
               "The name of the .odoc file given with -o must start with \
                'page-'.")
    | None, Some odoc_dir -> (
        match parent_id_opt with
        | None -> Ok Fpath.(v odoc_dir / fname ())
        | Some parent_id_str ->
            Ok Fpath.(v odoc_dir // v parent_id_str / fname ()))
    | None, None -> Error (`Msg "Either -o or --output-dir must be given.")
  in
  (* Matching [odoc compile], the page is named after its .odoc file. *)
  let page_name output =
    Odoc_odoc.Compile.name_of_output ~prefix:"page-"
      (Odoc_odoc.Fs.File.of_string (Fpath.to_string output))
  in
  let page output =
    let parent_id =
      match parent_id_opt with
      | Some parent_id_str -> Odoc_odoc.Compile.mk_id parent_id_str
      | None -> None
    in
    let id =
      Odoc_model.Paths.Identifier.Mk.leaf_page
        (parent_id, Odoc_model.Names.PageName.make_std (page_name output))
    in
    let content, warnings = parse id input_s in
    (mk_page input_s id content, warnings)
  in
  match output with
  | Error (`Msg m) ->
      Printf.eprintf "%s\n%!" m;
      exit 1
  | Ok output ->
      let page, warnings = page output in
      Odoc_odoc.Fs.Directory.mkdir_p
        (Odoc_odoc.Fs.Directory.of_string
           (Fpath.to_string (Fpath.parent output)));
      Odoc_odoc.Odoc_file.save_page output ~warnings page

open Cmdliner

let input =
  let doc = "Input markdown file." in
  Arg.(required & pos 0 (some file) None & info ~doc ~docv:"FILE" [])

let parent_id =
  let doc =
    "Parent id. This defines both the location of the resulting odoc file as \
     well as the location of the eventual html or other file."
  in
  Arg.(
    value & opt (some string) None & info ~docv:"PARENT" ~doc [ "parent-id" ])

let output_dir =
  let doc =
    "Output file directory. The output file will be put in the parent-id path \
     below this. Not needed when $(b,-o) is given."
  in
  Arg.(value & opt (some string) None & info ~docv:"PATH" ~doc [ "output-dir" ])

let output_file =
  let doc =
    "Output file path; overrides the path computed from $(b,--parent-id) and \
     $(b,--output-dir). Its name must start with $(b,page-), and the page is \
     named after it (matching $(b,odoc compile)): $(b,-o dir/page-foo.odoc) \
     produces a page $(i,foo) under the parent set by $(b,--parent-id), \
     regardless of $(i,dir)."
  in
  Arg.(value & opt (some string) None & info ~docv:"PATH.odoc" ~doc [ "o" ])

let cmd =
  let doc = "Compile a markdown file to an odoc page-*.odoc file." in
  let info = Cmd.info "odoc-md" ~doc in
  Cmd.v info Term.(const run $ input $ parent_id $ output_dir $ output_file)

let () = Cmdliner.(exit @@ Cmd.eval cmd)
