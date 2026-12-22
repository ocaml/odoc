(* translates Windows paths into Unix paths *)
let translate_paths =
  let double_backslash = Str.regexp {|\([^\]+\)\\|} in
  let single_backslash = Str.regexp {|\([^\]+\)\|} in
  fun line ->
    line
    |> Str.global_replace double_backslash "\\1/"
    |> Str.global_replace single_backslash "\\1/"

(* implementation of [col -b] *)
let col_b line =
  let buf = Bytes.of_string line in
  let cursor = ref 0 in
  String.iteri
    (fun i -> function
      | '\b' ->
          (* move cursor back, but not below 0 *)
          cursor := max (pred !cursor) 0
      | c ->
          Bytes.set buf !cursor c;
          incr cursor)
    line;
  (* extract the (potentially shorter) string *)
  Bytes.sub_string buf 0 !cursor

let () =
  let rec loop () =
    match Stdlib.read_line () with
    | line ->
        let line = line |> translate_paths |> col_b in
        print_endline line;
        loop ()
    | exception End_of_file -> ()
  in
  loop ()
