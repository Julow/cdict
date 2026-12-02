type format = I4 | I8 | I16 | I24 | I32 | U4 | U8 | U16 | U24 | U32
type t = format * bytes

let format_to_string = function
  | I4 -> "I4"
  | I8 -> "I8"
  | I16 -> "I16"
  | I24 -> "I24"
  | I32 -> "I32"
  | U4 -> "U4"
  | U8 -> "U8"
  | U16 -> "U16"
  | U24 -> "U24"
  | U32 -> "U32"

let set_int24_be b i v =
  Bytes.set_int16_be b i (v asr 8);
  Bytes.set_uint8 b (i + 2) (v land 0xFF)

let set_uint24_be b i v =
  Bytes.set_uint16_be b i (v lsr 8);
  Bytes.set_uint8 b (i + 2) (v land 0xFF)

let get_int24_be b i =
  (Bytes.get_int16_be b i lsl 8) lor Bytes.get_uint8 b (i + 2)

let get_uint24_be b i =
  (Bytes.get_uint16_be b i lsl 8) lor Bytes.get_uint8 b (i + 2)

let unsafe_int32_to_uint =
  assert (Sys.word_size = 64);
  (* Copied from Int32.unsigned_to_int. *)
  let mask = (0xFFFF lsl 16) lor 0xFFFF in
  fun n -> Int32.to_int n land mask

(** Access and write functions working with indices instead of byte offsets. *)

(* 4-bit integers *)

let read_uint4 b off index =
  let v = Bytes.get_uint8 b (off + (index lsr 1)) in
  if index land 1 = 1 then v lsr 4 else v land 0xF

let write_uint4 b off index v =
  let index' = off + (index lsr 1) in
  let v = v land 0xF in
  let v' = Bytes.get_uint8 b index' in
  let v =
    if index land 1 = 1 then (v lsl 4) lor (v' land 0xF)
    else v lor (v' land 0xF0)
  in
  Bytes.set_uint8 b index' v

let read_int4 b off index =
  let v = read_uint4 b off index in
  if v land 0x8 = 0 then v else ~-1 land lnot 0xF lor v

let write_int4 = write_uint4
let int4_array_size len = (len + 1) / 2

(* Signed *)
let read_int8 b off index = Bytes.get_int8 b (off + index)
let write_int8 b off index v = Bytes.set_int8 b (off + index) v
let read_int16 b off index = Bytes.get_int16_be b (off + (index * 2))
let write_int16 b off index v = Bytes.set_int16_be b (off + (index * 2)) v
let read_int24 b off index = get_int24_be b (off + (index * 3))
let write_int24 b off index v = set_int24_be b (off + (index * 3)) v

let read_int32 b off index =
  Int32.to_int (Bytes.get_int32_be b (off + (index * 4)))

let write_int32 b off index v =
  Bytes.set_int32_be b (off + (index * 4)) (Int32.of_int v)

(* Unsigned *)
let read_uint8 b off index = Bytes.get_uint8 b (off + index)
let write_uint8 b off index v = Bytes.set_uint8 b (off + index) v
let read_uint16 b off index = Bytes.get_uint16_be b (off + (index * 2))
let write_uint16 b off index v = Bytes.set_uint16_be b (off + (index * 2)) v
let read_uint24 b off index = get_uint24_be b (off + (index * 3))
let write_uint24 b off index v = set_uint24_be b (off + (index * 3)) v

let read_uint32 b off index =
  unsafe_int32_to_uint (Bytes.get_int32_be b (off + (index * 4)))

let write_uint32 b off index v =
  Bytes.set_int32_be b (off + (index * 4)) (Int32.of_int v)

(** Returns the [get], [set] and [array_size] functions and the bounds *)
let format_specs = function
  | I4 -> (read_int4, write_int4, int4_array_size, -0x8, 0x7)
  | I8 -> (read_int8, write_int8, Fun.id, -0x80, 0x7F)
  | I16 -> (read_int16, write_int16, ( * ) 2, -0x8000, 0x7FFF)
  | I24 -> (read_int24, write_int24, ( * ) 3, -0x800000, 0x7FFFFF)
  | I32 -> (read_int32, write_int32, ( * ) 4, -0x80000000, 0x7FFFFFFF)
  | U4 -> (read_uint4, write_uint4, int4_array_size, 0, 0xF)
  | U8 -> (read_uint8, write_uint8, Fun.id, 0, 0xFF)
  | U16 -> (read_uint16, write_uint16, ( * ) 2, 0, 0xFFFF)
  | U24 -> (read_uint24, write_uint24, ( * ) 3, 0, 0xFFFFFF)
  | U32 -> (read_uint32, write_uint32, ( * ) 4, 0, 0xFFFFFFFF)

let mk format ar =
  let _get, setf, array_size, _min, _max = format_specs format in
  let ar_len = Array.length ar in
  let b = Bytes.create (array_size ar_len) in
  for i = 0 to ar_len - 1 do
    setf b 0 i (Array.unsafe_get ar i)
  done;
  (format, b)

let invalid_array () =
  invalid_arg "Sized_int_array: Array cannot be represented"

let format_of_integer n_abs signed =
  if signed then
    if n_abs <= 0x7F then if n_abs <= 0x7 then I4 else I8
    else if n_abs <= 0x7FFF then I16
    else if n_abs <= 0x7FFFFF then I24
    else if n_abs <= 0x7FFFFFFF then I32
    else invalid_array ()
  else if n_abs <= 0xFF then if n_abs <= 0xF then U4 else U8
  else if n_abs <= 0xFFFF then U16
  else if n_abs <= 0xFFFFFF then U24
  else if n_abs <= 0xFFFFFFFF then U32
  else invalid_array ()

let rec min_and_max min_ max_ ar i =
  if i >= Array.length ar then (min_, max_)
  else
    let n = ar.(i) in
    min_and_max (Int.min n min_) (Int.max n max_) ar (i + 1)

let detect_format ?signed ar =
  if Array.length ar = 0 then match signed with Some true -> I8 | _ -> U8
  else
    let first = ar.(0) in
    let min, max_ = min_and_max first first ar 1 in
    let signed = match signed with Some s -> s | None -> min < 0 in
    (* [+ 1] so that [-128] because [127] as they both fit on one byte. *)
    let min_abs = if min < 0 then ~-min - 1 else min in
    let max_abs = Int.max min_abs max_ in
    format_of_integer max_abs signed

let mk_detect ?signed ar = mk (detect_format ?signed ar) ar

let check_bounds' format min max v =
  if v < min || v > max then
    invalid_arg
      (Printf.sprintf "Sized_int_array: %d doesn't fit in format %s" v
         (format_to_string format))

let get (format, b) i =
  let get, _set, _size, _min, _max = format_specs format in
  get b 0 i

let set (format, b) i v =
  let _get, set, _size, min, max = format_specs format in
  check_bounds' format min max v;
  set b 0 i v

let format = fst
let size_bytes (_, b) = Bytes.length b

let length (format, b) =
  let l = Bytes.length b in
  match format with
  | I4 | U4 -> l * 2
  | I8 | U8 -> l
  | I16 | U16 -> l / 2
  | I24 | U24 -> l / 3
  | I32 | U32 -> l / 4

let check_bounds format v =
  let _get, _set, _size, min, max = format_specs format in
  check_bounds' format min max v

let bytes_get b ~offset format i =
  let get, _set, _size, _min, _max = format_specs format in
  get b offset i

let bytes_set b ~offset format i v =
  let _get, set, _size, min, max = format_specs format in
  check_bounds' format min max v;
  set b offset i v

let string_get s ~offset format i =
  bytes_get (Bytes.unsafe_of_string s) ~offset format i
