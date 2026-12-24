(*
 * Copyright (c) 2014 Leo White <lpw25@cl.cam.ac.uk>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

open Odoc_model
open Names

module Id = Paths.Identifier
module P = Paths.Path

module StringMap = Map.Make(String)

module LocHashtbl = Hashtbl.Make(struct
    type t = Location.t
    let equal l1 l2 = l1 = l2
    let hash = Hashtbl.hash
  end)

type t =
  { modules : Id.Module.t Ident.tbl;
    parameters : Id.FunctorParameter.t Ident.tbl;
    module_paths : P.Module.t Ident.tbl;
    module_types : Id.ModuleType.t Ident.tbl;
    types : Id.DataType.t Ident.tbl;
    exceptions: Id.Exception.t Ident.tbl;
    extensions: Id.Extension.t Ident.tbl;
    constructors: Id.Constructor.t Ident.tbl;
    values: Id.Value.t Ident.tbl;
    classes : Id.Class.t Ident.tbl;
    class_types : Id.ClassType.t Ident.tbl;
    kind_abbreviations : Id.KindAbbreviation.t Ident.tbl;
    kinds_in_scope : Ident.t StringMap.t;
    modules_in_scope : Ident.t StringMap.t;
    loc_to_ident : Id.t LocHashtbl.t;
    shadowed : Ident.t list;
  }

let empty () =
  { modules = Ident.empty;
    parameters = Ident.empty;
    module_paths = Ident.empty;
    module_types = Ident.empty;
    types = Ident.empty;
    exceptions = Ident.empty;
    constructors = Ident.empty;
    extensions = Ident.empty;
    values = Ident.empty;
    classes = Ident.empty;
    class_types = Ident.empty;
    kind_abbreviations = Ident.empty;
    kinds_in_scope = StringMap.empty;
    modules_in_scope = StringMap.empty;
    loc_to_ident = LocHashtbl.create 100;
    shadowed = [];
  }

(* The boolean is an override for whether it should be hidden - true only for
   items introduced by extended open *)
type item = [
    `Module of Ident.t * bool * Location.t option
  | `ModuleType of Ident.t * bool * Location.t option
  | `Type of Ident.t * bool * Location.t option
  | `KindAbbreviation of Ident.t * bool * Location.t option
  | `Constructor of Ident.t * Ident.t * Location.t option
  (* Second ident.t is for the type parent *)
  | `Value of Ident.t * bool * Location.t option
  | `Class of Ident.t * Ident.t * Ident.t * Ident.t option * bool * Location.t option
  | `ClassType of Ident.t * Ident.t * Ident.t option * bool * Location.t option
  | `Exception of Ident.t * Location.t option
  (* Exceptions needs to be added to the [loc_to_ident] table. *)
  | `Extension of Ident.t * Location.t option
  (* Extension constructor also need to be added to the [loc_to_ident] table,
     since they get an entry in the [uid_to_loc] table. *)
]

type items =
  [ item
  | `Include of item list
]

let extract_visibility =
  let open Compat in
  function
  | Sig_type (_, _, _, vis)
  | Sig_module (_, _, _, _, vis)
  | Sig_modtype (_, _, vis)
  | Sig_value (_, _, vis)
  | Sig_class (_, _, _, vis)
  | Sig_class_type (_, _, _, vis)
#if defined OXCAML
  | Sig_jkind (_, _, vis)
#endif
  | Sig_typext (_, _, _, vis) ->
      vis

let rec extract_signature_type_items vis items =
  let open Compat in
  match items with
  | item :: rest ->
    let vis' = extract_visibility item in
    if vis = vis' then
      let hidden = vis' = Hidden in
      extract_signature_type_items_extract vis ~hidden item rest
    else
      extract_signature_type_items_skip vis item rest
  | [] -> []

and extract_signature_type_items_extract vis ~hidden item rest =
  let open Compat in
  match item, rest with
    | Sig_type(id, td, _, _), _ ->
      if Btype.is_row_name (Ident.name id)
      then extract_signature_type_items vis rest
      else
        let constrs = match td.type_kind with
#if OCAML_VERSION < (5,2,0)
          | Types.Type_abstract -> []
#else
          | Types.Type_abstract _ -> []
#endif
#if defined OXCAML
          | Type_record (_, _, _) -> []
          | Type_record_unboxed_product (_, _, _) -> []
#else
          | Type_record (_, _) -> []
#endif
#if OCAML_VERSION < (4,13,0)
          | Type_variant cstrs ->
#elif defined OXCAML
          | Type_variant (cstrs, _, _) ->
#else
          | Type_variant (cstrs, _) ->
#endif
            List.map (fun c -> `Constructor (c.Types.cd_id, id, Some c.cd_loc)) cstrs
          | Type_open -> []
#if OCAML_VERSION >= (5,5,0)
          | Type_external _ -> []
#endif
          in
        `Type (id, hidden, None) :: constrs @ extract_signature_type_items vis rest

    | Sig_module(id, _, _, _, _), _ ->
      `Module (id, hidden, None) :: extract_signature_type_items vis rest

#if defined OXCAML
    | Sig_jkind(id, _, _), _ ->
      `KindAbbreviation (id, hidden, None) :: extract_signature_type_items vis rest
#endif

    | Sig_modtype(id, _, _), _ ->
      `ModuleType (id, hidden, None) :: extract_signature_type_items vis rest

    | Sig_value(id, _, _), _ ->
      `Value (id, hidden, None) :: extract_signature_type_items vis rest
#if OCAML_VERSION < (5,1,0)
    | Sig_class(id, _, _, _),
      Sig_class_type(ty_id, _, _, _)
      :: Sig_type(obj_id, _, _, _)
      :: Sig_type(cl_id, _, _, _) :: _ ->
      `Class (id, ty_id, obj_id, Some cl_id, hidden, None)
      :: extract_signature_type_items vis rest

    | Sig_class_type(id, _, _, _),
      Sig_type(obj_id, _, _, _) :: Sig_type(cl_id, _, _, _) :: _ ->
      `ClassType (id, obj_id, Some cl_id, hidden, None)
      :: extract_signature_type_items vis rest
#else
    | Sig_class(id, _, _, _),
      Sig_class_type(ty_id, _, _, _) :: Sig_type(obj_id, _, _, _) :: _ ->
      `Class (id, ty_id, obj_id, None, hidden, None)
      :: extract_signature_type_items vis rest

    | Sig_class_type(id, _, _, _), Sig_type(obj_id, _, _, _) :: _ ->
      `ClassType (id, obj_id, None, hidden, None)
      :: extract_signature_type_items vis rest
#endif

    | Sig_typext (id, constr, Text_exception, _), _ ->
      `Exception (id, Some constr.ext_loc)
      :: extract_signature_type_items vis rest

    | Sig_typext (id, constr, _, _), _ ->
      `Extension (id, Some constr.ext_loc)
      :: extract_signature_type_items vis rest

  | Sig_class _, _
  | Sig_class_type _, _ -> assert false

and extract_signature_type_items_skip vis item rest =
  let open Compat in
  match item, rest with
  | Sig_class_type _, Sig_type _ :: Sig_type _ :: rest
  | Sig_class _, Sig_class_type _ :: Sig_type _ :: Sig_type _ :: rest
  | Sig_typext  _, rest
  | Sig_modtype _, rest
  | Sig_module _, rest
  | Sig_type _, rest
#if defined OXCAML
  | Sig_jkind _, rest
#endif
  | Sig_value  _, rest ->
    extract_signature_type_items vis rest

  | Sig_class _, _
  | Sig_class_type _, _ -> assert false


let rec extract_extended_open o =
  let open Typedtree in
  (* Items bound by an [open struct] nested in this one are not part of
     [open_bound_items], but the types in it can still refer to them. *)
  let rec nested me =
    match me.mod_desc with
    | Tmod_structure str ->
        Odoc_utils.List.concat_map
          (function
            | { str_desc = Tstr_open o; _ } -> extract_extended_open o
            | _ -> [])
          str.str_items
    | Tmod_constraint (me, _, _, _) -> nested me
    | _ -> []
  in
  extract_signature_type_items Hidden (Compat.signature o.open_bound_items)
  @ nested o.open_expr


let rec extract_signature_tree_items : bool -> Typedtree.signature_item list -> items list = fun hide_item items ->
  let open Typedtree in
  match items with
  | { sig_desc = Tsig_type (_, decls); _} :: rest ->
    Odoc_utils.List.concat_map (fun decl ->
      if Btype.is_row_name (Ident.name decl.typ_id)
      then []
      else
        `Type (decl.typ_id, hide_item, Some decl.typ_loc) ::
        match decl.typ_kind with
          Ttype_abstract -> []
        | Ttype_variant constrs -> List.map (fun c -> `Constructor (c.cd_id, decl.typ_id, Some c.cd_loc)) constrs
        | Ttype_record _ -> []
#if defined OXCAML
        | Ttype_record_unboxed_product _ -> []
#endif
        | Ttype_open -> []
#if OCAML_VERSION >= (5,5,0)
        | Ttype_external _ -> []
#endif
          )
      decls @ extract_signature_tree_items hide_item rest

    | { sig_desc = Tsig_exception { tyexn_constructor; _ }; _ } :: rest ->
       `Exception (tyexn_constructor.ext_id, Some tyexn_constructor.ext_loc) :: extract_signature_tree_items hide_item rest

  | { sig_desc = Tsig_typext { tyext_constructors; _ }; _} :: rest ->
    let x = List.map (fun { ext_id; ext_loc; _ } -> `Extension (ext_id, Some ext_loc)) tyext_constructors in
    x @ extract_signature_tree_items hide_item rest


#if OCAML_VERSION >= (4,10,0)
  | { sig_desc = Tsig_module { md_id = Some id; _ }; sig_loc; _} :: rest ->
      [`Module (id, hide_item, Some sig_loc)] @ extract_signature_tree_items hide_item rest
  | { sig_desc = Tsig_module _; _ } :: rest ->
      extract_signature_tree_items hide_item rest
  | { sig_desc = Tsig_recmodule mds; _} :: rest ->
    List.fold_right (
      fun md items ->
        match md.md_id with
        | Some id -> `Module (id, hide_item, Some md.md_loc) :: items
        | None -> items)
      mds [] @ extract_signature_tree_items hide_item rest
#else 
  | { sig_desc = Tsig_module{ md_id; _}; _} :: rest ->
      [`Module (md_id, hide_item, None)] @ extract_signature_tree_items hide_item rest
  | { sig_desc = Tsig_recmodule mds; _ } :: rest ->
    List.map (fun md -> `Module (md.md_id, hide_item, None))
      mds @ extract_signature_tree_items hide_item rest
#endif
  | { sig_desc = Tsig_value {val_id; _}; sig_loc; _ } :: rest->
      [`Value (val_id, hide_item, Some sig_loc)] @ extract_signature_tree_items hide_item rest
#if OCAML_VERSION >= (5,6,0)
  | { sig_desc = Tsig_primitive {prim_id; _}; sig_loc; _ } :: rest->
      [`Value (prim_id, hide_item, Some sig_loc)] @ extract_signature_tree_items hide_item rest
#endif
  | { sig_desc = Tsig_modtype mtd; sig_loc; _} :: rest ->
      [`ModuleType (mtd.mtd_id, hide_item, Some sig_loc)] @ extract_signature_tree_items hide_item rest
#if defined OXCAML
  | {sig_desc = Tsig_include (incl, _); _ } :: rest ->
#else
  | {sig_desc = Tsig_include incl; _ } :: rest ->
#endif
      [`Include (extract_signature_type_items Exported (Compat.signature incl.incl_type))] @ extract_signature_tree_items hide_item rest
  | {sig_desc = Tsig_attribute attr; _ } :: rest ->
      let hide_item = if Doc_attr.is_stop_comment attr then not hide_item else hide_item in
      extract_signature_tree_items hide_item rest
  | {sig_desc = Tsig_class cls; _} :: rest ->
      List.map
        (fun cld ->
            let typehash =
#if OCAML_VERSION < (5,1,0)
            Some cld.ci_id_typehash
#else
            None
#endif
          in
          `Class (cld.ci_id_class, cld.ci_id_class_type, cld.ci_id_object, typehash, hide_item, Some cld.ci_id_name.loc))
            cls @ extract_signature_tree_items hide_item rest
  | { sig_desc = Tsig_class_type cltyps; _ } :: rest ->
    List.map
      (fun clty ->
          let typehash =
#if OCAML_VERSION < (5,1,0)
            Some clty.ci_id_typehash
#else
            None
#endif
            in
            
            `ClassType (clty.ci_id_class_type, clty.ci_id_object, typehash, hide_item, Some clty.ci_id_name.loc))
              cltyps @ extract_signature_tree_items hide_item rest
    | { sig_desc = Tsig_modsubst ms; sig_loc; _ } :: rest ->
      [`Module (ms.ms_id, hide_item, Some sig_loc )] @ extract_signature_tree_items hide_item rest
    | { sig_desc = Tsig_typesubst ts; sig_loc; _} :: rest ->
      List.map (fun decl -> `Type (decl.typ_id, hide_item, Some sig_loc)) 
        ts @ extract_signature_tree_items hide_item rest
#if OCAML_VERSION >= (4,13,0)
    | { sig_desc = Tsig_modtypesubst mtd; sig_loc; _ } :: rest ->
      [`ModuleType (mtd.mtd_id, hide_item, Some sig_loc)] @ extract_signature_tree_items hide_item rest
#endif
    | { sig_desc = Tsig_open _;_} :: rest -> extract_signature_tree_items hide_item rest
#if defined OXCAML
    | { sig_desc = Tsig_jkind jkd; _} :: rest ->
        `KindAbbreviation (jkd.jkind_id, hide_item, Some jkd.jkind_loc)
        :: extract_signature_tree_items hide_item rest
#endif
    | [] -> []

let rec read_pattern hide_item pat =
  let open Typedtree in
  match pat.pat_desc with
#if OCAML_VERSION < (5,2,0)
  | Tpat_var(id, loc) ->
#elif defined OXCAML
  | Tpat_var { id; name = loc; _ } | Tpat_fun_layout { id; name = loc; _ } ->
#else
  | Tpat_var(id, loc, _) ->
#endif
    [`Value(id, hide_item, Some loc.loc)]
#if OCAML_VERSION < (5,2,0)
  | Tpat_alias(pat, id, loc) ->
#elif defined OXCAML
  | Tpat_alias { pattern = pat; id; name = loc; _ } ->
#elif OCAML_VERSION < (5,4,0)
  | Tpat_alias(pat, id, loc, _) ->
#else
  | Tpat_alias(pat, id, loc, _, _) ->
#endif
    `Value(id, hide_item, Some loc.loc) :: read_pattern hide_item pat
#if defined OXCAML
  | Tpat_record(pats, _, _) ->
#else
  | Tpat_record(pats, _) ->
#endif
      List.concat (List.map (fun (_, _, pat) -> read_pattern hide_item pat) pats)
#if defined OXCAML
  | Tpat_record_unboxed_product(pats, _, _) ->
      List.concat (List.map (fun (_, _, pat) -> read_pattern hide_item pat) pats)
#endif
#if defined OXCAML
  | Tpat_construct(_, _, _, pats, _) ->
      List.concat (List.map (fun (_, pat) -> read_pattern hide_item pat) pats)
#elif OCAML_VERSION < (4,13,0)
  | Tpat_construct(_, _, pats)
#else
  | Tpat_construct(_, _, pats, _)
#endif
#if defined OXCAML
  | Tpat_array (_, _, pats) ->
      List.concat (List.map (fun pat -> read_pattern hide_item pat) pats)
#elif OCAML_VERSION < (5,4,0)
  | Tpat_array pats ->
    List.concat (List.map (fun pat -> read_pattern hide_item pat) pats)
#else
  | Tpat_array (_,pats) ->
    List.concat (List.map (fun pat -> read_pattern hide_item pat) pats)
#endif
  | Tpat_tuple pats ->
#if OCAML_VERSION >= (5,4,0) || defined OXCAML
     List.concat (List.map (fun (_lbl,pat) -> read_pattern hide_item pat) pats)
#else
     List.concat (List.map (fun pat -> read_pattern hide_item pat) pats)
#endif
#if defined OXCAML
  | Tpat_unboxed_tuple pats ->
      List.concat (List.map (fun (_, pat, _) -> read_pattern hide_item pat) pats)
#endif
  | Tpat_or(pat, _, _)
  | Tpat_variant(_, Some pat, _)
  | Tpat_lazy pat -> read_pattern hide_item pat
  | Tpat_any | Tpat_constant _ | Tpat_variant(_, None, _) -> []
#if OCAML_VERSION < (4,11,0)
  | Tpat_exception pat -> read_pattern hide_item pat
#endif
#if defined OXCAML
  | Tpat_unboxed_unit -> []
  | Tpat_unboxed_bool _ -> []
#endif

let rec extract_structure_tree_items : bool -> Typedtree.structure_item list -> items list = fun hide_item items ->
  let open Typedtree in
    match items with
    | { str_desc = Tstr_type (_, decls); _ } :: rest -> (* TODO: handle rec_flag *)
  Odoc_utils.List.concat_map (fun decl ->
      `Type (decl.typ_id, hide_item, Some decl.typ_loc) ::
        (match decl.typ_kind with
          Ttype_abstract -> []
        | Ttype_variant constrs -> List.map (fun c -> `Constructor (c.cd_id, decl.typ_id, Some c.cd_loc)) constrs
        | Ttype_record _ -> []
#if defined OXCAML
        | Ttype_record_unboxed_product _ -> []
#endif
        | Ttype_open -> []
#if OCAML_VERSION >= (5,5,0)
        | Ttype_external _ -> []
#endif
          ))
           decls @ extract_structure_tree_items hide_item rest

    | { str_desc = Tstr_exception { tyexn_constructor; _ }; _ } :: rest ->
       `Exception (tyexn_constructor.ext_id, Some tyexn_constructor.ext_loc) :: extract_structure_tree_items hide_item rest

  | { str_desc = Tstr_typext { tyext_constructors; _ }; _} :: rest ->
    let x = List.map (fun { ext_id; ext_loc; _ } -> `Extension (ext_id, Some ext_loc)) tyext_constructors in
    x @ extract_structure_tree_items hide_item rest

    | { str_desc = Tstr_value (_, vbs); _ } :: rest -> (*TODO: handle rec_flag *)
   ( List.map (fun vb -> read_pattern hide_item vb.vb_pat) vbs
      |> List.flatten) @ extract_structure_tree_items hide_item rest

#if OCAML_VERSION >= (4,10,0)
    | { str_desc = Tstr_module { mb_id = Some id; mb_loc; _}; _} :: rest ->
      [`Module (id, hide_item, Some mb_loc)] @ extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_module _; _} :: rest -> extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_recmodule mbs; _ } :: rest ->
        List.fold_right 
          (fun mb items ->
            match mb.mb_id with
            | Some id -> `Module (id, hide_item, Some mb.mb_loc) :: items
            | None -> items) mbs [] @ extract_structure_tree_items hide_item rest
#else
    | { str_desc = Tstr_module { mb_id; mb_loc; _}; _} :: rest ->
        [`Module (mb_id, hide_item, Some mb_loc)] @ extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_recmodule mbs; _} :: rest ->
        List.map (fun mb -> `Module (mb.mb_id, hide_item, None))
          mbs @ extract_structure_tree_items hide_item rest
#endif
    | { str_desc = Tstr_modtype mtd; str_loc; _} :: rest ->
        [`ModuleType (mtd.mtd_id, hide_item, Some str_loc)] @ extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_include incl; _ } :: rest ->
        [`Include (extract_signature_type_items Exported (Compat.signature incl.incl_type))] @ extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_attribute attr; _} :: rest ->
        let hide_item = if Doc_attr.is_stop_comment attr then not hide_item else hide_item in
        extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_class cls; _ } :: rest ->
        List.map
          (fun (cld, _) ->
             `Class (cld.ci_id_class,
               cld.ci_id_class_type, cld.ci_id_object,
#if OCAML_VERSION < (5,1,0)
               Some cld.ci_id_typehash,
#else
               None,
#endif
              hide_item, Some cld.ci_id_name.loc
             )) cls @ extract_structure_tree_items hide_item rest
    | {str_desc = Tstr_class_type cltyps; _ } :: rest ->
        List.map
          (fun (_, _, clty) ->
             `ClassType (clty.ci_id_class_type,
               clty.ci_id_object,
#if OCAML_VERSION < (5,1,0)
               Some clty.ci_id_typehash,
#else
               None,
#endif
              hide_item, Some clty.ci_id_name.loc
             )) cltyps @ extract_structure_tree_items hide_item rest
    | { str_desc = Tstr_open o; _ } :: rest ->
        ((extract_extended_open o) :> items list)  @ extract_structure_tree_items hide_item rest
#if OCAML_VERSION >= (5,6,0)
    | { str_desc = Tstr_primitive {prim_id; _}; str_loc; _ } :: rest ->
      [`Value (prim_id, false, Some str_loc)] @ extract_structure_tree_items hide_item rest
#else
    | { str_desc = Tstr_primitive {val_id; _}; str_loc; _ } :: rest ->
      [`Value (val_id, false, Some str_loc)] @ extract_structure_tree_items hide_item rest
#endif
    | { str_desc = Tstr_eval _; _} :: rest -> extract_structure_tree_items hide_item rest
#if defined OXCAML
    | { str_desc = Tstr_jkind jkd; _ } :: rest ->
        `KindAbbreviation (jkd.jkind_id, hide_item, Some jkd.jkind_loc)
        :: extract_structure_tree_items hide_item rest
#endif
    | [] -> []


let flatten_includes : items list -> item list = fun items ->
  List.map (function
    | `Type _
    | `KindAbbreviation _
    | `Constructor _
    | `Module _
    | `ModuleType _
    | `Value _
    | `Class _
    | `Exception _
    | `Extension _
    | `ClassType _ as x -> [x]
    | `Include xs -> xs) items |> List.flatten

let type_name_exists name items =
  List.exists (function | `Type (id', _, _) when Ident.name id' = name -> true | _ -> false) items

let kind_abbreviation_name_exists name items =
  List.exists (function | `KindAbbreviation (id', _, _) when Ident.name id' = name -> true | _ -> false) items

let value_name_exists name items =
    List.exists (function | `Value (id', _, _) when Ident.name id' = name -> true | _ -> false) items

let module_name_exists name items =
  List.exists (function | `Module (id', _, _) when Ident.name id' = name -> true | _ -> false) items

let module_type_name_exists name items = 
  List.exists (function | `ModuleType (id', _, _) when Ident.name id' = name -> true | _ -> false) items

let class_name_exists name items =
  List.exists (function | `Class (id',_,_,_,_,_) when Ident.name id' = name -> true | _ -> false) items

let class_type_name_exists name items =
  List.exists (function | `ClassType (id',_,_,_,_) when Ident.name id' = name -> true | _ -> false) items

let add_items : Id.Signature.t -> item list -> t -> t = fun parent items env ->
  let open Odoc_model.Paths.Identifier in
  let rec inner items env =
    match items with
    | `Type (t, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = type_name_exists name rest in
      let identifier, shadowed =
        if is_shadowed
        then Mk.type_(parent, TypeName.shadowed_of_string name), t :: env.shadowed
        else Mk.type_(parent, (if is_hidden_item then TypeName.hidden_of_string else TypeName.make_std) name), env.shadowed
      in
      let types = Ident.add t identifier env.types in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with types; shadowed }

    | `KindAbbreviation (t, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = kind_abbreviation_name_exists name rest in
      let identifier, shadowed =
        if is_shadowed
        then Mk.kind_abbreviation(parent, KindName.shadowed_of_string name), t :: env.shadowed
        else Mk.kind_abbreviation(parent, (if is_hidden_item then KindName.hidden_of_string else KindName.make_std) name), env.shadowed
      in
      let kind_abbreviations = Ident.add t identifier env.kind_abbreviations in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with kind_abbreviations; shadowed }

    | `Constructor (t, t_parent, loc) :: rest ->
      let name = Ident.name t in
      let identifier =
        let parent = Ident.find_same t_parent env.types  in
        Mk.constructor(parent, ConstructorName.make_std name)
      in
      let constructors = Ident.add t identifier env.constructors in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with constructors }

    | `Exception (t, loc) :: rest ->
      let name = Ident.name t in
      let identifier = Mk.exception_(parent, ExceptionName.make_std name) in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      let exceptions = Ident.add t identifier env.exceptions in
      inner rest {env with exceptions }

    | `Extension (t, loc) :: rest ->
      let name = Ident.name t in
      let identifier = Mk.extension(parent, ExtensionName.make_std name) in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      let extensions = Ident.add t identifier env.extensions in
      inner rest {env with extensions }

    | `Value (t, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = value_name_exists name rest in
      let identifier, shadowed =
        if is_shadowed
        then Mk.value(parent, ValueName.shadowed_of_string name), t :: env.shadowed
        else Mk.value(parent, (if is_hidden_item then ValueName.hidden_of_string else ValueName.make_std) name), env.shadowed
      in
      let values = Ident.add t identifier env.values in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with values; shadowed }

    | `ModuleType (t, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = module_type_name_exists name rest in
      let identifier, shadowed =
        if is_shadowed
        then Mk.module_type(parent, ModuleTypeName.shadowed_of_string name), t :: env.shadowed
        else Mk.module_type(parent,(if is_hidden_item then ModuleTypeName.hidden_of_string else ModuleTypeName.make_std) name), env.shadowed
      in
      let module_types = Ident.add t identifier env.module_types in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with module_types; shadowed }

    | `Module (t, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = module_name_exists name rest in
      let identifier, shadowed =
        if is_shadowed 
        then Mk.module_(parent, ModuleName.shadowed_of_string name), t :: env.shadowed
        else Mk.module_(parent, (if is_hidden_item then ModuleName.hidden_of_string else ModuleName.make_std) name), env.shadowed
      in
      let path = `Identifier(identifier, is_hidden_item || is_shadowed) in
      let modules = Ident.add t identifier env.modules in
      let module_paths = Ident.add t path env.module_paths in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with modules; module_paths; shadowed }

    | `Class (t,t2,t3,t4, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = class_name_exists name rest in
      let class_types = match t4 with
        | None -> [t;t2;t3]
        | Some t4 -> [t;t2;t3;t4]
      in
      let identifier, shadowed =
        if is_shadowed 
        then Mk.class_(parent, TypeName.shadowed_of_string name), class_types @ env.shadowed
        else Mk.class_(parent, (if is_hidden_item then TypeName.hidden_of_string else TypeName.make_std) name), env.shadowed
      in

      let classes =
        List.fold_right (fun id classes -> Ident.add id identifier classes)
          class_types env.classes in
      
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());

      inner rest { env with classes; shadowed }

    | `ClassType (t,t2,t3, is_hidden_item, loc) :: rest ->
      let name = Ident.name t in
      let is_shadowed = class_type_name_exists name rest in
      let class_types = match t3 with
        | None -> [t;t2]
        | Some t3 -> [t;t2;t3]
      in
      let identifier, shadowed =
        if is_shadowed 
        then Mk.class_type(parent, TypeName.shadowed_of_string name), class_types @ env.shadowed
        else Mk.class_type(parent, (if is_hidden_item then TypeName.hidden_of_string else TypeName.make_std) name), env.shadowed
      in
      let class_types =
        List.fold_right (fun id class_types -> Ident.add id identifier class_types)
          class_types env.class_types in
      (match loc with | Some l -> LocHashtbl.add env.loc_to_ident l (identifier :> Id.any) | _ -> ());
      inner rest { env with class_types; shadowed }

    | [] -> env
    in inner items env

let identifier_of_loc : t -> Location.t -> Odoc_model.Paths.Identifier.t option = fun env loc ->
  try Some (LocHashtbl.find env.loc_to_ident loc) with Not_found -> None

let iter_located_identifier : t -> (Location.t -> Odoc_model.Paths.Identifier.t -> unit) -> unit = fun env f ->
  LocHashtbl.iter f env.loc_to_ident

let add_signature_tree_items : Paths.Identifier.Signature.t -> Typedtree.signature -> t -> t = 
  fun parent sg env ->
    let items = extract_signature_tree_items false sg.sig_items |> flatten_includes in
    add_items parent items env

let add_structure_tree_items : Paths.Identifier.Signature.t -> Typedtree.structure -> t -> t =
  fun parent sg env ->
  let items = extract_structure_tree_items false sg.str_items |> flatten_includes in
  add_items parent items env

let handle_signature_type_items : Paths.Identifier.Signature.t -> Compat.signature -> t -> t =
  fun parent sg env ->
    let items = extract_signature_type_items Exported sg in
    add_items parent items env

let add_parameter parent id name env =
  let hidden = ModuleName.is_hidden name in
  let oid = Odoc_model.Paths.Identifier.Mk.parameter(parent, name) in
  let path = `Identifier (oid, hidden) in
  let module_paths = Ident.add id path env.module_paths in
  let modules = Ident.add id oid env.modules in
  let parameters = Ident.add id oid env.parameters in
  let modules_in_scope = StringMap.add (Ident.name id) id env.modules_in_scope in
  { env with module_paths; modules; parameters; modules_in_scope }

let scope_module env id =
  { env with
    modules_in_scope = StringMap.add (Ident.name id) id env.modules_in_scope }

let scope_kind_abbreviation env id =
  { env with
    kinds_in_scope = StringMap.add (Ident.name id) id env.kinds_in_scope }

let scope_signature env sg =
  List.fold_left
    (fun env (item : Types.signature_item) ->
      match item with
#if OCAML_VERSION >= (4,8,0)
      | Sig_module (id, _, _, _, _) -> scope_module env id
#else
      | Sig_module (id, _, _) -> scope_module env id
#endif
#if defined OXCAML
      | Sig_jkind (id, _, _) -> scope_kind_abbreviation env id
#endif
      | _ -> env)
    env sg

let add_module_arg parent id name env =
  let oid = Odoc_model.Paths.Identifier.Mk.(parameter (parent, name)) in
  let path = `Identifier (oid, false) in
  let module_paths = Ident.add id path env.module_paths in
  let modules = Ident.add id oid env.modules in
  { env with module_paths; modules }, oid

let find_module env id =
  Ident.find_same id env.module_paths

let find_module_identifier env id =
  Ident.find_same id env.modules

let find_parameter_identifier env id =
  Ident.find_same id env.parameters

let find_module_type env id =
  Ident.find_same id env.module_types

let find_type_identifier env id =
  Ident.find_same id env.types

let find_kind_abbreviation_identifier env id =
  Ident.find_same id env.kind_abbreviations

let find_constructor_identifier env id =
  Ident.find_same id env.constructors

let find_exception_identifier env id =
  Ident.find_same id env.exceptions

let find_extension_identifier env id =
  Ident.find_same id env.extensions

let find_value_identifier env id =
  Ident.find_same id env.values

(** Lookup a type in the environment. If it isn't found, it means it's a core
    type. *)
let find_type env id =
  try Some (Ident.find_same id env.types :> Id.Path.Type.t)
  with Not_found -> (
    try Some (Ident.find_same id env.classes :> Id.Path.Type.t)
    with Not_found -> (
      try Some (Ident.find_same id env.class_types :> Id.Path.Type.t)
      with Not_found -> None))

let find_class_type env id =
  try
    (Ident.find_same id env.classes :> Id.Path.ClassType.t)
  with Not_found ->
    (Ident.find_same id env.class_types :> Id.Path.ClassType.t)

let find_class_identifier env id =
  Ident.find_same id env.classes

let find_class_type_identifier env id =
  Ident.find_same id env.class_types

let ident_is_global_or_predef id =
#if defined OXCAML
  Ident.is_global_or_predef id
#else
  Ident.persistent id
#endif

let is_shadowed
 env id =
    List.mem id env.shadowed
module Path = struct

#if defined OXCAML
  let rec read_global_name (n : Global_module.Name.t) : Paths.Path.Instance.t =
    (* OxCaml parameterized library application "Lib[Param:Impl][P2:I2]" *)
    let base = `Root (ModuleName.make_std n.head) in
    List.fold_left
      (fun acc (arg : Global_module.Name.argument) ->
        let param =
          ModuleName.make_std
            (Global_module.Parameter_name.to_string arg.param)
        in
        `ApplyParam (acc, param, read_global_name arg.value))
      base n.args

  let module_of_id id =
    match Ident.to_global id with
    | Some ({ Global_module.Name.args = _ :: _; _ } as n) ->
        (read_global_name n :> Paths.Path.Module.t)
    | _ -> `Root (ModuleName.of_ident id)
#else
  let module_of_id id = `Root (ModuleName.of_ident id)
#endif

  let read_module_ident env id =
    if ident_is_global_or_predef id then
      module_of_id id
    else
      try find_module env id
      with Not_found -> assert false

  let read_module_type_ident env id =
    try
      `Identifier (find_module_type env id, false)
    with Not_found -> assert false

  let read_type_ident env id =
    match find_type env id with
    | Some id -> `Identifier (id , false)
    | None -> `Resolved (`CoreType (TypeName.of_ident id))

  let read_value_ident env id : Paths.Path.Value.t =
    `Identifier (find_value_identifier env id, false)

  let read_class_type_ident env id : Paths.Path.ClassType.t =
    try
      `Identifier (find_class_type env id, false)
    with Not_found ->
      `DotT (`Root (ModuleName.make_std "*"), (TypeName.of_ident id))
      (* TODO remove this hack once the fix for PR#6650
         is in the OCaml release *)

  (*  When a type is a classtype path (with a #), the # is stripped off because
      each ident is mapped to the identifier named for the ident without a
      hash. e.g. in the following, we take the name of the identifier from
      cd_id_class, and therefore even [Pident #u/10] will map to identifier
      [u].
      
      Typedtree.Tsig_class_type
      [{Typedtree.ci_virt = Asttypes.Concrete; ci_params = [];
        ci_id_name = {Asttypes.txt = ...; loc = ...}; ci_id_class = u/13[14];
        ci_id_class_type = u/12[14]; ci_id_object = u/11[14];
        ci_id_typehash = #u/10[14];
      
      For a dotted path though, we have to strip the # off manually here, so
      [read_class_type] and [read_type] both need the following function. 
  *)
  let strip_hash s =
    if s.[0]='#' then String.sub s 1 (String.length s - 1) else s

  let rec read_module : t -> Path.t -> Paths.Path.Module.t = fun env -> function
    | Path.Pident id -> read_module_ident env id
    | Path.Pdot(p, s) -> `Dot(read_module env p, ModuleName.make_std s)
    | Path.Papply(p, arg) -> `Apply(read_module env p, read_module env arg)
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty _ -> assert false
#endif

  let read_module_type env = function
    | Path.Pident id -> read_module_type_ident env id
    | Path.Pdot(p, s) -> `DotMT(read_module env p, ModuleTypeName.make_std s)
    | Path.Papply(_, _)-> assert false
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty _ -> assert false
#endif

  let read_class_type env = function
    | Path.Pident id -> read_class_type_ident env id
    | Path.Pdot(p, s) -> `DotT(read_module env p, TypeName.make_std (strip_hash s))
    | Path.Papply(_, _)-> assert false
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty _ -> assert false
#endif

#if OCAML_VERSION < (5,1,0)
  let read_type env = function
#else
    let rec read_type env = function
#endif
    | Path.Pident id -> read_type_ident env id
    | Path.Pdot(p, s) ->
        `DotT(read_module env p, TypeName.make_std (strip_hash s))
    | Path.Papply(_, _)-> assert false
#if defined OXCAML
    | Path.Pextra_ty (p, Punboxed_ty) ->
        `Unbox (read_type env p)
#endif
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty (p,_) -> read_type env p
#endif

  let read_kind_abbreviation_ident env id :
      Paths.Path.KindAbbreviation.t option =
    match Ident.find_same id env.kind_abbreviations with
    | id -> Some (`Identifier (id, false))
    | exception Not_found when Ident.is_predef id ->
          Some (`Resolved (`CoreKind (KindName.of_ident id)))
    | exception Not_found -> None

  let read_kind_abbreviation env :
      Path.t -> Paths.Path.KindAbbreviation.t option = function
    | Path.Pident id -> read_kind_abbreviation_ident env id
    | Path.Pdot (p, s) -> Some (`DotK (read_module env p, KindName.make_std s))
    | Path.Papply (_, _) -> assert false (* functor applications are not kind *)
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty _ -> assert false
#endif

#if OCAML_VERSION >= (5,4,0)
  let ldot p s = (p.Location.txt, s.Location.txt)
#else
  let ldot p s = (p, s)
#endif

  let rec read_module_longident env : Longident.t -> Paths.Path.Module.t =
    function
    | Longident.Lident s -> (
        match StringMap.find_opt s env.modules_in_scope with
        | Some id when ident_is_global_or_predef id -> module_of_id id
        | Some id -> (
            try find_module env id
            with Not_found -> `Root (ModuleName.make_std s))
        | None -> `Root (ModuleName.make_std s))
    | Longident.Ldot (p, s) ->
        let p, s = ldot p s in
        `Dot (read_module_longident env p, ModuleName.make_std s)
    | Longident.Lapply (f, a) ->
        let f, a = ldot f a in
        `Apply (read_module_longident env f, read_module_longident env a)

#if defined OXCAML
  let is_predef_kind_name s =
    List.exists (fun id -> Ident.name id = s) Predef.all_predef_jkinds
#else
  let is_predef_kind_name _ = false
#endif

  let read_kind_abbreviation_longident env :
      Longident.t -> Paths.Path.KindAbbreviation.t option = function
    | Longident.Lident s -> (
        match StringMap.find_opt s env.kinds_in_scope with
        | Some id -> read_kind_abbreviation_ident env id
        | None when is_predef_kind_name s ->
            Some (`Resolved (`CoreKind (KindName.make_std s)))
        | None -> None)
    | Longident.Ldot (p, s) ->
        let p, s = ldot p s in
        Some (`DotK (read_module_longident env p, KindName.make_std s))
    | Longident.Lapply _ -> assert false

  let read_value env = function
    | Path.Pident id -> read_value_ident env id
    | Path.Pdot(p, s) -> `DotV(read_module env p, ValueName.make_std s)
    | Path.Papply(_, _) -> assert false
#if OCAML_VERSION >= (5,1,0)
    | Path.Pextra_ty _ -> assert false
#endif

end

module Fragment = struct

  let lmap read_module = function
    | Longident.Lident s -> `Dot (`Root, s)
#if OCAML_VERSION >= (5,4,0)
    | Longident.Ldot (p,s) -> `Dot (read_module p.txt, s.txt)
#else
    | Longident.Ldot (p,s) -> `Dot (read_module p, s)
#endif
    | _ -> assert false


  let rec read_module : Longident.t -> Paths.Fragment.Module.t =
    fun l -> lmap (fun p -> (read_module p :> Paths.Fragment.Signature.t)) l

  let read_module_type : Longident.t -> Paths.Fragment.ModuleType.t =
    lmap (fun p -> (read_module p:>Paths.Fragment.Signature.t ))

  let read_type = lmap (fun p -> (read_module p:> Paths.Fragment.Signature.t))

end
