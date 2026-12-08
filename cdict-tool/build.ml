open Aosp_parser

type word = { freq : int; alias : string option }

let mk_word ~freq ?alias w = (w, { freq; alias })
let mk_words ~freq ?alias l = List.rev_map (mk_word ~freq ?alias) l
let mk_aliases ~freq w = List.rev_map (fun alias -> mk_word ~freq ~alias w)

(** Handle substitutions and shortcuts. *)
let build ~dict_name ~subst words =
  Printf.printf "Built dictionary %S (%d words)\n%!" dict_name
    (List.length words);
  let words =
    List.fold_left
      (fun acc w ->
        let freq = w.w_freq in
        let acc =
          mk_words ~freq ~alias:w.w (Substitutions.apply subst w.w) @ acc
        in
        match w.w_shortcuts with
        | [] -> (w.w, { freq; alias = None }) :: acc
        | aliases -> mk_words ~freq aliases @ mk_aliases ~freq w.w aliases @ acc)
      [] words
    (* Remove duplicates words that also have the same metadata. Also, order the
       duplicate words. *)
    |> List.sort_uniq compare
  in
  Cdict_builder.of_list ~name:dict_name
    ~freq:(fun w -> w.freq)
    ~alias:(fun w -> w.alias)
    words

let parse_aosp_combined ~fname ~dict_name ~subst =
  let open Aosp_parser in
  let wordlist = In_channel.with_open_text fname (parse ~fname) in
  build ~dict_name ~subst wordlist.words

let parse_newline_separated ~fname ~dict_name ~subst =
  let wordlist = In_channel.(with_open_text fname input_lines) in
  let counts = Hashtbl.create (List.length wordlist) in
  List.iter
    (fun w ->
      let c = try Hashtbl.find counts w with Not_found -> 0 in
      Hashtbl.replace counts w (c + 1))
    wordlist;
  let words =
    Hashtbl.fold
      (fun w w_freq acc -> { w; w_freq; w_shortcuts = [] } :: acc)
      counts []
  in
  build ~dict_name ~subst words

let parse_file fname ~dict_name ~subst =
  Printf.printf "Parsing %S\n%!" fname;
  match Filename.extension fname with
  | ".combined" -> parse_aosp_combined ~fname ~dict_name ~subst
  | _ -> parse_newline_separated ~fname ~dict_name ~subst

let parse_files_into_cdict_builders ~subst inputs =
  if not (List.exists (fun (n, _) -> n = "main") inputs) then
    Format.eprintf "Warning: No dictionary named \"main\" specified@\n";
  List.map (fun (dict_name, path) -> parse_file path ~dict_name ~subst) inputs

let main subst_file output inputs =
  try
    let subst = Substitutions.of_file_opt subst_file in
    let ds = parse_files_into_cdict_builders ~subst inputs in
    Out_channel.with_open_bin output (fun out_chan ->
        Cdict_builder.output ds out_chan);
    Printf.printf "Done.\n%!"
  with Failure msg ->
    Printf.eprintf "Error: %s\n%!" msg;
    exit 1
