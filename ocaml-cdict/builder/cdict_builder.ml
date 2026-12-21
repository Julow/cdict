open Constants

module Optimized = struct
  (** Encode a trie into a form closer to libcdict's format, taking advantages
      of possible optimisations. *)

  module Id : sig
    type t = private int

    val fresh : unit -> t
    val compare : t -> t -> int
  end = struct
    type t = int

    let _uniq = ref 0

    let fresh () =
      incr _uniq;
      !_uniq (* Starts at 1. *)

    let compare = Int.compare
  end

  module IdMap = Map.Make (Id)

  type tr = { final : bool; next : Id.t }

  type branches = {
    labels : string;  (** Labels encodes a binary tree. *)
    branches : tr array;  (** Same length as [labels]. *)
    numbers : int array;  (** Same length as [labels]. *)
  }

  type node = Branches of branches | Prefix of string * tr

  type t = node IdMap.t * Id.t
  (** Second argument is the root id. *)

  let add ids node =
    let id = Id.fresh () in
    (IdMap.add id node ids, id)

  let find = IdMap.find

  let encode_branches brs =
    let length = List.length brs in
    let tree = Complete_tree.(to_array (of_sorted_list brs)) in
    let labels = String.init length (fun i -> fst tree.(i)) in
    let branches = Array.map (fun (_, (_, tr)) -> tr) tree in
    let numbers = Array.map (fun (_, (n, _)) -> n) tree in
    Branches { labels; branches; numbers }

  module Seen = Dfa.Id.Map
  open Dfa

  let rec fold_prefix dfa prefix next final =
    (* The maximum prefix length is [C.c_PREFIX_MAX_LENGTH]. *)
    if final > 0 || String.length prefix >= C.c_PREFIX_MAX_LENGTH then
      (prefix, next, final)
    else
      match state dfa next with
      | [ { c; next; number = 0; final } ] ->
          let prefix = prefix ^ String.make 1 c in
          fold_prefix dfa prefix next final
      | _ -> (prefix, next, final)

  (** Create empty prefix nodes to represent duplicate words. *)
  let rec fold_final ids next final =
    if final > 1 then
      let ids, next, _ = fold_final ids next (final - 1) in
      let ids, next = add ids (Prefix ("", { final = true; next })) in
      (ids, next, true)
    else (ids, next, final > 0)

  let rec node_of_dfa seen ids dfa sti =
    match Seen.find_opt sti !seen with
    | Some id -> (ids, id)
    | None ->
        let ids, id = node_of_dfa_uncached seen ids dfa (Dfa.state dfa sti) in
        seen := Seen.add sti id !seen;
        (ids, id)

  and node_of_dfa_uncached seen ids dfa = function
    | [ { c; next; number = 0; final } ] ->
        let prefix, next, final =
          fold_prefix dfa (String.make 1 c) next final
        in
        let ids, next = node_of_dfa seen ids dfa next in
        let ids, next, final = fold_final ids next final in
        add ids (Prefix (prefix, { next; final }))
    | trs ->
        let ids, branches =
          List.fold_right
            (fun { c; next; number; final } (ids, acc) ->
              let ids, next = node_of_dfa seen ids dfa next in
              let ids, next, final = fold_final ids next final in
              (ids, (c, (number, { next; final })) :: acc))
            trs (ids, [])
        in
        assert (branches = List.sort compare branches);
        let node = encode_branches branches in
        add ids node

  let of_dfa dfa =
    let seen = ref Seen.empty in
    node_of_dfa_uncached seen IdMap.empty dfa (Dfa.root_state dfa)
end

module Freq : sig
  (** Encode an array of frequency into a 4 bits integer array using logarithmic
      partitioning, losing precision. *)

  type t = private string

  val of_int_array : int array -> t

  val size : t -> int
  (** Size in bytes *)

  val get : t -> int -> int
  (** Get the frequency at the specified index. *)

  val to_int_list : t -> int list
  (** Append an extra [0] at the end if the number of frequency was originally
      odd. *)
end = struct
  type t = string

  let buckets = 0x10

  let make length f =
    let s = Bytes.create ((length + 1) / 2) in
    for f_i = 0 to length - 1 do
      let s_i = f_i / 2 in
      let freq =
        let freq = f f_i land 0xF in
        if f_i land 1 = 0 then freq else (freq lsl 4) lor Bytes.get_uint8 s s_i
      in
      Bytes.set_uint8 s s_i freq
    done;
    Bytes.unsafe_to_string s

  let of_int_array freq =
    (* Cluster frequencies into [buckets] buckets using a logarithmic
       scale. This compresses frequencies to a 4-bits number by loosing
       information. This works well for dictionaries with many infrequent words
       and few frequent ones. *)
    let log_ n = log (1. +. float n) in
    let min_freq = Array.fold_left min max_int freq in
    let max_log = log_ (Array.fold_left max 0 freq - min_freq) in
    let scale = float (buckets - 1) in
    let bucket i =
      int_of_float (log_ (freq.(i) - min_freq) *. scale /. max_log)
    in
    let bucket = if max_log <= 0. then fun _ -> 0 else bucket in
    make (Array.length freq) bucket

  let size = String.length

  let get t i =
    let c = Char.code t.[i / 2] in
    let c = if i land 1 = 0 then c else c lsr 4 in
    c land 0xF

  let to_int_list t = List.init (size t * 2) (get t)
end

module Aliases = struct
  (** An associative table from word indexes to word indexes implemented as a
      complete binary tree encoded as arrays. *)

  type t = {
    keys : Sized_int_array.t;
    values : Sized_int_array.t;
    length : int;
  }

  (** Search for the entry in the array where [cmp] returns [0]. [cmp x] must
      return an integer smaller than [0] when the searched entry is smaller than
      [x] and an integer bigger than [0] when it is bigger than [x]. *)
  let bsearch ar cmp =
    let rec loop ar cmp lo hi =
      if lo >= hi then None
      else
        let mid = (lo + hi) / 2 in
        let d = cmp ar.(mid) in
        if d = 0 then Some mid
        else if d < 0 then loop ar cmp lo mid
        else loop ar cmp (mid + 1) hi
    in
    loop ar cmp 0 (Array.length ar)

  let empty () =
    let ar = Sized_int_array.mk U8 [||] in
    { keys = ar; values = ar; length = 0 }

  let of_sorted_list ~alias words =
    let input_length = Array.length words in
    let ar = Dynarray.create () in
    let search w = bsearch words (fun (w', _) -> String.compare w w') in
    let rec resolve seen w =
      if List.mem w seen then (* Alias loop *) None
      else
        match search w with
        | Some i as r -> (
            match alias (snd words.(i)) with
            | Some w' -> resolve (w :: seen) w'
            | None -> r)
        | None -> None
    in
    let resolve w = resolve [] w in
    for i = 0 to input_length - 1 do
      match Option.bind (alias (snd words.(i))) resolve with
      | Some i2 -> Dynarray.add_last ar (i, i2)
      | None -> ()
    done;
    let ar = Dynarray.to_array ar |> Complete_tree.of_sorted_array in
    let mk_sized f = Sized_int_array.mk_detect ~signed:false (Array.map f ar) in
    { keys = mk_sized fst; values = mk_sized snd; length = Array.length ar }
end

type 'a t = {
  name : string;
  dfa : Optimized.t;
  freq : Freq.t;
  aliases : Aliases.t;
}

let of_list ~name ~freq ?alias words =
  (* Stable sort to keep the relative order of duplicated words. *)
  let words =
    List.stable_sort (fun (a, _) (b, _) -> String.compare a b) words
  in
  (* Drop the empty word. *)
  let words = List.drop_while (fun (w, _) -> w = "") words in
  let words = Array.of_list words in
  let dfa =
    Dfa.of_sorted_iter (fun f -> Array.iter (fun (w, _) -> f w) words)
    |> Optimized.of_dfa
  in
  let freq = Freq.of_int_array (Array.map (fun (_, data) -> freq data) words) in
  let aliases =
    match alias with
    | Some alias -> Aliases.of_sorted_list ~alias words
    | None -> Aliases.empty ()
  in
  { name; dfa; freq; aliases }

module Buf = struct
  type t = { mutable b : bytes; mutable end_ : int }
  (** Not using [Buffer] because we need to write back into already written data
      as we want to place some nodes before others. *)

  let create initial_size = { b = Bytes.create initial_size; end_ = 0 }
  let to_string b = Bytes.sub_string b.b 0 b.end_
  let output out_chan b = Out_channel.output out_chan b.b 0 b.end_

  module Open = struct
    let w_int32 b node_off off i =
      Sized_int_array.check_bounds I32 i;
      Bytes.set_int32_be b.b (node_off + off) (Int32.of_int i)

    let w_uint8 b node_off off i =
      Sized_int_array.check_bounds U8 i;
      Bytes.set_uint8 b.b (node_off + off) i

    let w_int24 b node_off off i =
      Sized_int_array.check_bounds I24 i;
      Sized_int_array.set_int24_be b.b (node_off + off) i

    (* let w_bzero b node_off off len = Bytes.fill b.b (node_off + off) len '\000' *)

    let w_str b node_off off s =
      Bytes.blit_string s 0 b.b (node_off + off) (String.length s)

    let w_bytes b node_off off s =
      Bytes.blit s 0 b.b (node_off + off) (Bytes.length s)
  end

  include Open
end

module Ptr : sig
  type t

  val v : final:bool -> int -> t

  val null : final:bool -> t
  (** Null pointer. Not the same as [v ~final 0]. *)

  val encode : node_off:int -> t -> int
end = struct
  type t = { final : bool; address : int option }

  let v ~final address = { final; address = Some address }
  let null ~final = { final; address = None }

  let encode ~node_off { final; address } =
    let final_flag = if final then C.flag_PTR_FLAG_FINAL else 0 in
    (* Offsets are relative *)
    let offset = match address with Some a -> a - node_off | None -> 0 in
    assert (offset land C.mask_PTR_OFFSET_MASK = offset);
    final_flag lor offset
end

module Writer = struct
  open Buf.Open

  let[@inline] align2 offset =
    let down = offset land lnot 1 in
    if down = offset then down else down + 2

  module Seen = Optimized.IdMap

  let alloc b n =
    let off = b.Buf.end_ in
    let off = align2 off in
    let end_ = off + n in
    b.end_ <- end_;
    let b_len = Bytes.length b.b in
    if end_ > b_len then (
      let newb = Bytes.create (end_ * 2) in
      Bytes.blit b.b 0 newb 0 b_len;
      b.b <- newb);
    off

  let format_t_of_array ar =
    match Sized_int_array.format ar with
    | I4 | U4 -> C.c_FORMAT_4_BITS
    | I8 | U8 -> C.c_FORMAT_8_BITS
    | I16 | U16 -> C.c_FORMAT_16_BITS
    | I24 | U24 -> C.c_FORMAT_24_BITS
    | I32 | U32 -> C.c_FORMAT_32_BITS

  (** Encode the 'next_ptr' field of a prefix node as a 1 element array. *)
  let encode_next_ptr ptr =
    let format =
      match Sized_int_array.detect_format ~signed:true [| ptr |] with
      | I4 -> Sized_int_array.I8
      | f -> f
    in
    Sized_int_array.mk format [| ptr |]

  let rec write_node seen b nodes { Optimized.final; next } =
    let address =
      match Seen.find_opt next !seen with
      | Some address -> address
      | None ->
          let address =
            match Optimized.find next nodes with
            (* | exception Not_found -> . *)
            (* Pointers to the empty branch node are turned into null pointers.
            *)
            | Optimized.Branches { labels = ""; _ } -> None
            | Prefix (p, tr) -> Some (write_prefix_node seen b nodes p tr)
            | Branches brs -> Some (write_branches_node seen b nodes brs)
          in
          seen := Seen.add next address !seen;
          address
    in
    match address with
    | Some address -> Ptr.v ~final address
    | None -> Ptr.null ~final

  and write_prefix_node seen b nodes p next =
    (* Like for branches nodes, write the next node before, to compress the
       'next_ptr' field according to the needs. *)
    let next_ptr = write_node seen b nodes next in
    let off = alloc b 0 in
    let next_ptr = encode_next_ptr (Ptr.encode ~node_off:off next_ptr) in
    let next_ptr_format = format_t_of_array next_ptr in
    let len = String.length p in
    let prefix_start_off = S.prefix_t + Sized_int_array.size_bytes next_ptr in
    let header =
      (len lsl C.c_PREFIX_LENGTH_OFFSET)
      lor (next_ptr_format lsl C.c_PREFIX_NEXT_PTR_FORMAT_OFFSET)
      lor C.tag_PREFIX
    in
    let off' = alloc b (prefix_start_off + len) in
    assert (off = off');
    w_uint8 b off O.prefix_t_header header;
    w_bytes b off O.prefix_t_next_ptr (snd next_ptr);
    w_str b off prefix_start_off p;
    off

  and write_branches_node seen b nodes { labels; branches; numbers } =
    (* Write all the children nodes before, to compress the 'branches' array
        according to the needs. *)
    let branches = Array.map (fun tr -> write_node seen b nodes tr) branches in
    let off = alloc b 0 in
    let branches = Array.map (Ptr.encode ~node_off:off) branches in
    let branches = Sized_int_array.mk_detect ~signed:true branches in
    let numbers = Sized_int_array.mk_detect ~signed:false numbers in
    let length = String.length labels in
    let branches_start_off = S.branches_t + length in
    let numbers_start_off =
      branches_start_off + Sized_int_array.size_bytes branches
    in
    let header =
      (format_t_of_array branches lsl C.c_BRANCHES_BRANCHES_FORMAT_OFFSET)
      lor (format_t_of_array numbers lsl C.c_BRANCHES_NUMBERS_FORMAT_OFFSET)
      lor C.tag_BRANCHES
    in
    let off' =
      alloc b (numbers_start_off + Sized_int_array.size_bytes numbers)
    in
    assert (off = off');
    w_uint8 b off O.branches_t_header header;
    w_uint8 b off O.branches_t_length length;
    w_str b off O.branches_t_labels labels;
    w_bytes b off branches_start_off (snd branches);
    w_bytes b off numbers_start_off (snd numbers);
    off

  let write_aliases b dheader_off { Aliases.keys; values; length } =
    let keys_off = alloc b (Sized_int_array.size_bytes keys) in
    let values_off = alloc b (Sized_int_array.size_bytes values) in
    let header =
      (format_t_of_array keys lsl C.c_ALIASES_KEYS_FORMAT_OFFSET)
      lor (format_t_of_array values lsl C.c_ALIASES_VALUES_FORMAT_OFFSET)
    in
    w_bytes b keys_off 0 (snd keys);
    w_bytes b values_off 0 (snd values);
    w_uint8 b dheader_off O.dict_header_t_aliases_header header;
    w_int24 b dheader_off O.dict_header_t_aliases_length length;
    w_int32 b dheader_off O.dict_header_t_aliases_keys keys_off;
    w_int32 b dheader_off O.dict_header_t_aliases_values values_off

  (** Write [dict_header_t] fields to [dheader_off]. *)
  let write_tree b dheader_off { name; dfa = nodes, root_id; freq; aliases } =
    let seen = ref Seen.empty in
    let root_tr = { Optimized.final = false; next = root_id } in
    let root_ptr = write_node seen b nodes root_tr in
    let root_ptr = Ptr.encode ~node_off:0 root_ptr in
    let freq_off = alloc b (Freq.size freq) in
    let name_off = alloc b (String.length name + 1) in
    write_aliases b dheader_off aliases;
    w_int32 b dheader_off O.dict_header_t_name_off name_off;
    w_int32 b dheader_off O.dict_header_t_root_ptr root_ptr;
    w_int32 b dheader_off O.dict_header_t_freq_off freq_off;
    w_str b freq_off 0 (freq :> string);
    w_str b name_off 0 name;
    w_uint8 b name_off (String.length name) 0

  let write_trees b trees =
    let dict_count = List.length trees in
    let header_off = alloc b (S.header_t + (S.dict_header_t * dict_count)) in
    assert (header_off = 0);
    let dict_header i = header_off + S.header_t + (S.dict_header_t * i) in
    List.iteri (fun i tree -> write_tree b (dict_header i) tree) trees;
    w_str b header_off O.header_t_magic C.c_HEADER_MAGIC;
    w_uint8 b header_off O.header_t_version C.c_FORMAT_VERSION;
    w_uint8 b header_off O.header_t_dict_count dict_count
end

let to_buf trees =
  let b = Buf.create 1_000_000 in
  Writer.write_trees b trees;
  b

let to_string trees = Buf.to_string (to_buf trees)
let output trees out_chan = Buf.output out_chan (to_buf trees)

module Complete_tree = Complete_tree
module Sized_int_array = Sized_int_array
module Constants = Constants
