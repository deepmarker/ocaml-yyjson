include module type of Common

(** Type of a doc, i.e. memory holding JSON data. *)
type doc

(** Type of a value, i.e. an iterator on [doc]. *)
type va

(** [value] is [{doc; va}]. Necessary for use with ocplib-json-typed. *)
type value =
  { doc : doc
  ; va : va
  }

(** Raised by [view] on a value it cannot represent: a [Raw] value, produced
    by the [Number_as_raw] and [Bignum_as_raw] read flags, or an invalid
    one. *)
exception Unexpected_type of json_typ

(** [view value] is the generic JSON view used by [Json_encoding.Make].

    Numbers are returned as floats, so integers above 2^53 lose precision:
    use [int64_value] or [uint64_value] where exact integers matter. *)
val view
  :  value
  -> [ `A of value list
     | `Bool of bool
     | `Float of float
     | `Null
     | `O of (string * value) list
     | `String of string
     ]

type version =
  { major : int
  ; minor : int
  ; patch : int
  }

(** Version of the shared library linked at run time. *)
val version : version lazy_t

(** Version of the [yyjson.h] this binding was compiled against. It must
    agree with [version]: a skew silently shifts flag values and struct
    layouts. *)
val compiled_version : version lazy_t
val doc_get_root : doc -> va
val free_doc : doc -> unit
val value_of_doc : doc -> value
val doc_of_value : value -> doc

(** [obj_get value key] is the object member named [key], or [None] if
    [value] is not an object or the member is absent. The returned value is
    valid only while the source document is alive. *)
val obj_get : value -> string -> value option

(** [obj_get_string value key] copies and returns the string member named
    [key]. It is [None] if the member is absent or is not a JSON string. *)
val obj_get_string : value -> string -> string option

(** [typ value] is the value's JSON type. Unlike [view] it inspects the
    value without materialising anything, so it is the cheap way to branch
    on a value's shape or to report what was actually found. *)
val typ : value -> json_typ

(** [string_value value] copies and returns [value] when it is a JSON string. *)
val string_value : value -> string option

(** [packed_decimal value] reads a JSON string holding a plain decimal — an
    optional sign, digits with at most one point, no exponent — straight off
    the document without copying the string, and returns it packed into one
    int: [mantissa lsl 5 lor (exponent + 31)]. ["62817.99"] is
    [6281799 lsl 5 lor 29].

    Only a mantissa within +/-(2^57 - 1) and an exponent in [-31, 0] pack.
    Zeros trailing the point are kept if they fit and dropped if dropping
    them makes the decimal fit. Anything else — not a string, not such a
    decimal, or too long — is {!not_a_packed_decimal}, and a caller that has
    to accept it parses {!string_value} instead.

    This is [Jsondec.Decimal.t]'s immediate form, which is why the layout is
    the contract; nothing is allocated. *)
val packed_decimal : value -> int

(** [packed_decimal_at value ~length i] is {!packed_decimal} of element [i]
    of [value], an array of exactly [length] elements, read without building
    a handle for the element. {!not_a_packed_decimal} if [value] is not such
    an array, [i] is out of range, or the element is not a decimal that
    packs — a caller that has to tell those apart takes the general path. *)
val packed_decimal_at : value -> length:int -> int -> int

(** [float_at value ~length i] is element [i] of [value], an array of exactly
    [length] elements, as a float: any JSON number, as {!float_value} reads
    it, but without building a handle for the element and without boxing the
    result. [nan] if [value] is not such an array, [i] is out of range, or the
    element is not a number; so is a [NaN] the document was read allowing, and
    a caller that gets [nan] takes the general path, which tells them apart (and
    raises, where the document was freed). It is an [external] so that the
    float stays unboxed in every build profile. *)
external float_at
  :  value
  -> length:int
  -> int
  -> (float[@unboxed])
  = "ml_yyjson_get_float_at_byte" "ml_yyjson_get_float_at"
[@@noalloc]

(** [string_at value ~length i] is {!string_value} of element [i] of [value],
    an array of exactly [length] elements, read without a handle for the
    element. [None] on any mismatch, as {!packed_decimal_at}. *)
val string_at : value -> length:int -> int -> string option

(** [Int.min_int], which is no packed decimal's value. *)
val not_a_packed_decimal : int

(** [bool_value value] is the boolean, or [None] if [value] is not one. *)
val bool_value : value -> bool option

(** [float_value value] is any JSON number as a float, integer subtypes
    included. [None] if [value] is not a number. Integers above 2^53 lose
    precision here by definition: read those with [int64_value]. *)
val float_value : value -> float option

(** [int64_value value] returns an integral JSON number without converting it
    through a float. It is [None] for a real, and for an unsigned integer
    above [Int64.max_int] — use [uint64_value] for those. *)
val int64_value : value -> int64 option

(** [uint64_value value] returns the bit pattern of a non-negative integral
    JSON number. Values above [Int64.max_int] are returned negative and must
    be interpreted as unsigned. It is [None] for a real or a negative
    integer. *)
val uint64_value : value -> int64 option

(** [array_values value] returns the array elements without constructing a
    generic JSON view. *)
val array_values : value -> value array option

(** A cursor over an object's members.

    [obj_get] restarts the search for every member, so reading [n] members
    costs [n] searches. A cursor resumes where the previous lookup stopped,
    which reads them in one pass when the lookup order matches the
    document's key order — the usual case for a decoder that knows its
    fields at compile time. Keys that are out of order, or absent, are
    still found or reported correctly: the scan wraps around.

    A cursor borrows from its document and must not outlive it. *)
type obj_cursor

(** [obj_cursor value] is a cursor over [value]'s members, or [None] if it
    is not an object. *)
val obj_cursor : value -> obj_cursor option

(** [cursor_get cursor key] is the member named [key], or [None] if it is
    absent. Advances the cursor past the member it found. *)
val cursor_get : obj_cursor -> string -> value option

(** [arr_length value] is the number of array elements, or [None] if
    [value] is not an array. *)
val arr_length : value -> int option

(** [arr_fold value ~init ~f] folds over the array elements in order,
    stepping the document in place rather than building the intermediate
    array [array_values] returns. [None] if [value] is not an array. *)
val arr_fold : value -> init:'a -> f:('a -> value -> 'a) -> 'a option

(** [arr_get value i] is element [i], or [None] if [value] is not an array
    or [i] is out of range. Constant time on an array of scalars; on one
    holding arrays or objects it walks from the start. Each call re-checks
    the array, so to read several elements in order use {!arr_cursor}. *)
val arr_get : value -> int -> value option

(** A cursor over an array's elements, for reading them in order without
    re-checking the array at each step — the cheap way to read a short
    positional array such as a [[price, quantity]] level. It steps by
    container offset, so each step is O(1) even on arrays of arrays. Like
    {!obj_cursor}, it borrows from its document and must not outlive it. *)
type arr_cursor

(** [arr_cursor value] is a cursor at the first element, or [None] if
    [value] is not an array. *)
val arr_cursor : value -> arr_cursor option

(** [arr_remaining cursor] is the number of elements not yet returned. *)
val arr_remaining : arr_cursor -> int

(** [arr_cursor_next cursor] is the next element and advances past it, or
    [None] once every element has been returned. *)
val arr_cursor_next : arr_cursor -> value option

(** [obj_length value] is the number of members, or [None] if [value] is
    not an object. *)
val obj_length : value -> int option

(** [obj_fold value ~init ~f] folds over the members in document order,
    passing each name and value to [f]. [None] if [value] is not an
    object.

    This is for objects used as maps, whose keys are not known ahead of
    time. When the names {e are} known, {!obj_cursor} is cheaper: it neither
    copies a key nor visits a member you did not ask for. *)
val obj_fold : value -> init:'a -> f:('a -> string -> value -> 'a) -> 'a option

val of_file : ?flags:ReadFlag.t list -> string -> doc
val of_bigstring : ?flags:ReadFlag.t list -> ?pos:int -> ?len:int -> Bigstringaf.t -> doc
val of_string : ?flags:ReadFlag.t list -> ?pos:int -> ?len:int -> string -> doc
val to_file : ?flags:WriteFlag.t list -> doc -> string -> unit
val to_string : ?flags:WriteFlag.t list -> doc -> string
val to_string_val : ?flags:WriteFlag.t list -> doc -> va -> string

module Mutable = Mutable
