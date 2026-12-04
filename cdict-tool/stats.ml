open Cdict_builder.Constants
module Sarray = Cdict_builder.Sized_int_array

let fpf = Format.fprintf

module Array_format = struct
  type t = Sarray.format

  let _bits_formats =
    [
      (C.c_FORMAT_4_BITS, (Sarray.I4, Sarray.U4));
      (C.c_FORMAT_8_BITS, (I8, U8));
      (C.c_FORMAT_16_BITS, (I16, U16));
      (C.c_FORMAT_24_BITS, (I24, U24));
      (C.c_FORMAT_32_BITS, (I32, U32));
    ]

  let of_bits signed bits =
    let i, u = List.assoc bits _bits_formats in
    if signed then i else u

  let of_bits_field signed bits offset =
    of_bits signed ((bits lsr offset) land C.c_FORMAT_T_MASK)

  let compare = Stdlib.compare
  let to_string = Sarray.format_to_string
  let pp ppf t = fpf ppf "%s" (to_string t)
end

module Hist (Key : sig
  type t

  val compare : t -> t -> int
  val to_string : t -> string
end) =
struct
  module M = Map.Make (Key)

  type t = int M.t ref

  let create () = ref M.empty

  let count t k =
    let count = try M.find k !t + 1 with Not_found -> 1 in
    t := M.add k count !t

  let pp ppf t =
    fpf ppf "@[<hov 0>|";
    M.iter (fun k count -> fpf ppf " %2s: %-4d@ |" (Key.to_string k) count) !t;
    fpf ppf "@]"
end

module Hist_int = Hist (Int)
module Hist_format = Hist (Array_format)
module Htbl_int = Hashtbl.Make (Int)

type stats = {
  (* Branch nodes *)
  mutable b_count : int;
  b_lengths : Hist_int.t;
  b_formats : Hist_format.t;
  b_numbers_formats : Hist_format.t;
  (* Prefix nodes *)
  mutable p_count : int;
  p_lengths : Hist_int.t;
  p_next_ptr_formats : Hist_format.t;
  (* Transitions *)
  mutable t_count : int;
  mutable t_final : int;
  mutable t_nulls : int;
  (* Avoid traversing the same node twice. *)
  traversed : int Htbl_int.t;
}

let empty_stats () =
  {
    b_count = 0;
    b_lengths = Hist_int.create ();
    b_formats = Hist_format.create ();
    b_numbers_formats = Hist_format.create ();
    p_count = 0;
    p_lengths = Hist_int.create ();
    p_next_ptr_formats = Hist_format.create ();
    t_count = 0;
    t_final = 0;
    t_nulls = 0;
    traversed = Htbl_int.create 16000;
  }

let get_uint8 data offset field = String.get_uint8 data (offset + field)
let () = assert (Sys.word_size = 64)

(* let get_int24 data offset field = *)
(*   Sarray.get_int24_be (Bytes.unsafe_of_string data) (offset + field) *)

let get_int32 data offset field =
  Int32.to_int (String.get_int32_be data (offset + field))

let get_str0 data offset =
  let ends = String.index_from data offset '\x00' in
  String.sub data offset (ends - offset)

let rec traverse_nodes data parent_off ptr stats =
  let ptr' = ptr land C.mask_PTR_OFFSET_MASK in
  let is_final = ptr land C.flag_PTR_FLAG_FINAL <> 0 in
  stats.t_count <- stats.t_count + 1;
  if is_final then stats.t_final <- stats.t_final + 1;
  (* A null pointer doesn't point to any node, it is the end of a word. *)
  if ptr' <> 0 then (
    let off = parent_off + ptr' in
    let traversed =
      try Htbl_int.find stats.traversed off with Not_found -> 0
    in
    Htbl_int.replace stats.traversed off (traversed + 1);
    if traversed = 0 then
      let header = get_uint8 data off 0 in
      if header land C.mask_NODE_KIND_MASK = C.tag_BRANCHES then
        traverse_branches data off header stats
      else traverse_prefix data off header stats)
  else (
    assert is_final;
    stats.t_nulls <- stats.t_nulls + 1)

and traverse_branches data off header stats =
  let length = get_uint8 data off O.branches_t_length in
  let b_formats =
    Array_format.of_bits_field true header C.c_BRANCHES_BRANCHES_FORMAT_OFFSET
  in
  let b_numbers_formats =
    Array_format.of_bits_field false header C.c_BRANCHES_BRANCHES_FORMAT_OFFSET
  in
  stats.b_count <- stats.b_count + 1;
  Hist_int.count stats.b_lengths length;
  Hist_format.count stats.b_formats b_formats;
  Hist_format.count stats.b_numbers_formats b_numbers_formats;
  let branches_off = off + S.branches_t + length in
  for i = 0 to length - 1 do
    let ptr = Sarray.string_get data ~offset:branches_off b_formats i in
    traverse_nodes data off ptr stats
  done

and traverse_prefix data off header stats =
  let length = header lsr C.c_PREFIX_LENGTH_OFFSET in
  let next_ptr_format =
    Array_format.of_bits_field true header C.c_PREFIX_NEXT_PTR_FORMAT_OFFSET
  in
  let next_ptr =
    Sarray.string_get data ~offset:(off + O.prefix_t_next_ptr) next_ptr_format 0
  in
  stats.p_count <- stats.p_count + 1;
  Hist_int.count stats.p_lengths length;
  Hist_format.count stats.p_next_ptr_formats next_ptr_format;
  traverse_nodes data off next_ptr stats

let stats_dict data off ppf =
  let name =
    let name_off = get_int32 data off O.dict_header_t_name_off in
    get_str0 data name_off
  in
  let root_ptr = get_int32 data off O.dict_header_t_root_ptr in
  let aliases_length = get_uint8 data off O.dict_header_t_aliases_length in
  let aliases_keys_format, aliases_values_format =
    let header = get_uint8 data off O.dict_header_t_aliases_header in
    ( Array_format.of_bits_field false header C.c_ALIASES_KEYS_FORMAT_OFFSET,
      Array_format.of_bits_field false header C.c_ALIASES_VALUES_FORMAT_OFFSET
    )
  in
  let stats = empty_stats () in
  traverse_nodes data 0 root_ptr stats;
  fpf ppf "Dictionary %S@,Aliases: %d@,Aliases header: %a %a@,Nodes: %d@," name
    aliases_length Array_format.pp aliases_keys_format Array_format.pp
    aliases_values_format
    (stats.p_count + stats.b_count);
  fpf ppf
    "@[<v 2>Branch: %d@,\
     Lengths:@ %a@,\
     Branches format:@ %a@,\
     Numbers format:@ %a@]@,"
    stats.b_count Hist_int.pp stats.b_lengths Hist_format.pp stats.b_formats
    Hist_format.pp stats.b_numbers_formats;
  fpf ppf "@[<v 2>Prefix: %d@,Lengths:@ %a@,next_ptr format:@ %a@]@,"
    stats.p_count Hist_int.pp stats.p_lengths Hist_format.pp
    stats.p_next_ptr_formats;
  let hist_traversed = Hist_int.create () in
  Htbl_int.iter (fun _ c -> Hist_int.count hist_traversed c) stats.traversed;
  fpf ppf "@[<v 2>Transitions: %d@,Final: %d@,Nulls: %d@,References:@ %a@]"
    stats.t_count stats.t_final stats.t_nulls Hist_int.pp hist_traversed

let check_magic data =
  if not (String.starts_with ~prefix:C.c_HEADER_MAGIC data) then
    failwith "Not a dictionary"

let check_version data =
  if get_uint8 data 0 O.header_t_version <> C.c_FORMAT_VERSION then
    failwith "Bad version"

let stats_dicts data dict_count ppf =
  for i = 0 to dict_count - 1 do
    let off = O.header_t_dicts + (S.dict_header_t * i) in
    fpf ppf "@[<v 2>- %t@]@," (stats_dict data off)
  done

let main dict =
  let data = In_channel.(with_open_bin dict input_all) in
  check_magic data;
  check_version data;
  let dict_count = get_uint8 data 0 O.header_t_dict_count in
  Format.printf "@[<v>Size: %d bytes@,Dictionaries: %d@,%t@]@\n"
    (String.length data) dict_count
    (stats_dicts data dict_count)
