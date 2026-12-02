(** Represent an array of integer of 4, 8, 16 or 24 bits encoded in big-endian.

    In 4bits integers array, integers at pair indices are stored in the least
    significant bits and the integers at impair indices in the most significant
    bits. *)

(** Specifies the size and signedness of the integers encoded in the array. *)
type format = I4 | I8 | I16 | I24 | I32 | U4 | U8 | U16 | U24 | U32

type t = format * bytes

val mk : format -> int array -> t
(** Create a sized integer array from the integers in [ar] with the specified
    format. Integers from [ar] that do not fit the format are truncated. *)

val mk_detect : ?signed:bool -> int array -> t
(** Create a sized integer array from the integers in [ar]. The format of the
    resulting array is detected from the data.

    [~signed] can be passed to force the use of signed or unsigned integers.
    Integers from [ar] that do not fit the format are truncated, either because
    they do not fit in 24 bits or they are negative and [~signed:false] was
    passed.

    @raise Invalid_argument
      if the array cannot be represented (eg. one integer cannot be represented
      by the biggest supported format). *)

val get : t -> int -> int
(** [get t i] returns the [i]th integer in the array [t]. *)

val set : t -> int -> int -> unit
(** [set t i v] sets the [i]th integer in the array [t] to [v].

    @raise Invalid_argument if [v] doesn't fit the array's format. *)

val format : t -> format

val size_bytes : t -> int
(** Size of the array in bytes. *)

val length : t -> int
(** Number of elements in the array. For arrays of 4-bits integers, the returned
    length might be one more than the number of elements specified during
    creation. *)

val format_to_string : format -> string

val detect_format : ?signed:bool -> int array -> format
(** @raise Invalid_argument if the array cannot be represented. *)

(** Functions for working with big-endian 24-bits integers in bytes. *)

val set_int24_be : bytes -> int -> int -> unit
val set_uint24_be : bytes -> int -> int -> unit
val get_int24_be : bytes -> int -> int
val get_uint24_be : bytes -> int -> int

(** Functions for working with integer. *)

val check_bounds : format -> int -> unit
(** @raise Invalid_argument
      if the given value cannot be represented in the given format. *)

val bytes_get : bytes -> offset:int -> format -> int -> int
(** Read an element of a sized int array embedded in bytes at a specific offset.
    It can be misaligned. No bounds checks are done. *)

val bytes_set : bytes -> offset:int -> format -> int -> int -> unit
(** Write an element, see [bytes_get]. *)

val string_get : string -> offset:int -> format -> int -> int
(** Same as [bytes_get] over strings. *)
