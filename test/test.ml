open Base
open Sexplib.Std
open Yyjson
open Alcotest

(* Pin the header against the linked library rather than against a literal:
   a skew between the two shifts flag values and struct layouts, and a
   literal only breaks on every upgrade. *)
let version () =
  let compiled = Lazy.force compiled_version in
  let linked = Lazy.force version in
  check int "major" compiled.major linked.major;
  check int "minor" compiled.minor linked.minor;
  check int "patch" compiled.patch linked.patch
;;

let object_lookup () =
  let doc =
    of_string
      {|{"name":"value","nested":{"key":"a\u0000b"},"number":3,"real":3.5,"array":[1,2]}|}
  in
  let root = value_of_doc doc in
  check (option string) "string member" (Some "value") (obj_get_string root "name");
  check (option string) "missing member" None (obj_get_string root "missing");
  check (option string) "wrong member type" None (obj_get_string root "number");
  check
    (option int64)
    "integer member"
    (Some 3L)
    (Option.bind (obj_get root "number") ~f:int64_value);
  check
    (option int64)
    "real is not an integer"
    None
    (Option.bind (obj_get root "real") ~f:int64_value);
  let array = Option.bind (obj_get root "array") ~f:array_values |> Option.value_exn in
  check int "array length" 2 (Array.length array);
  check (option int64) "array value" (Some 2L) (int64_value array.(1));
  let nested = Option.value_exn (obj_get root "nested") in
  check (option string) "embedded NUL" (Some "a\000b") (obj_get_string nested "key");
  free_doc doc
;;

(* 64-bit integers above 2^53 read back exactly. *)
let equal_int64 ints =
  test_case "test_int" `Quick (fun () ->
    List.iter ints ~f:(fun i_str ->
      let doc = Yyjson.of_string i_str in
      let v = Yyjson.value_of_doc doc in
      check (option int64) i_str (Some (Int64.of_string i_str)) (int64_value v);
      free_doc doc))
;;

(* Regression tests for the findings in doc/yyjson-audit.md (2026-09-12).
   Each of these failed before that audit's fixes. *)

let read_flags () =
  let parses ?(flags = []) str =
    match of_string ~flags str with
    | _ -> true
    | exception Failure _ -> false
  in
  check bool "inf rejected by default" false (parses "1e999");
  check
    bool
    "Allow_inf_and_nan enables inf"
    true
    (parses ~flags:[ ReadFlag.Allow_inf_and_nan ] "1e999");
  check bool "comment rejected by default" false (parses "[1] //c");
  check
    bool
    "Allow_comments enables comments"
    true
    (parses ~flags:[ ReadFlag.Allow_comments ] "[1] //c");
  check
    bool
    "Allow_trailing_commas"
    true
    (parses ~flags:[ ReadFlag.Allow_trailing_commas ] "[1,]");
  check bool "Allow_bom" true (parses ~flags:[ ReadFlag.Allow_bom ] "\xef\xbb\xbf[1]")
;;

let raw_view () =
  let doc = of_string ~flags:[ ReadFlag.Number_as_raw ] "123" in
  check_raises "Raw is reported, not asserted" (Unexpected_type Raw) (fun () ->
    ignore (view (value_of_doc doc)))
;;

let embedded_nul () =
  let doc = of_string "{\"k\":\"a\\u0000b\"}" in
  let root = value_of_doc doc in
  let member = Option.value_exn (obj_get root "k") in
  check (option string) "obj_get_string" (Some "a\000b") (obj_get_string root "k");
  check (option string) "string_value" (Some "a\000b") (string_value member);
  (match view member with
   | `String s -> check string "view value" "a\000b" s
   | _ -> fail "expected a string");
  let kdoc = of_string "{\"a\\u0000b\":1}" in
  match view (value_of_doc kdoc) with
  | `O [ (k, _) ] -> check string "view key" "a\000b" k
  | _ -> fail "expected an object"
;;

let integers () =
  let v s = value_of_doc (of_string s) in
  let as_float s =
    match view (v s) with
    | `Float f -> f
    | _ -> Float.nan
  in
  check
    (option int64)
    "2^53+1 exactly"
    (Some 9007199254740993L)
    (int64_value (v "9007199254740993"));
  check
    (option int64)
    "int64 max"
    (Some Int64.max_value)
    (int64_value (v "9223372036854775807"));
  check
    (option int64)
    "int64 min"
    (Some Int64.min_value)
    (int64_value (v "-9223372036854775808"));
  check
    (option int64)
    "u64 above int64 max is rejected"
    None
    (int64_value (v "18446744073709551615"));
  check
    (option int64)
    "u64 bit pattern"
    (Some (-1L))
    (uint64_value (v "18446744073709551615"));
  check (option int64) "negative is not unsigned" None (uint64_value (v "-1"));
  check (option int64) "real is not an integer" None (int64_value (v "3.5"));
  (* These used to come back as -1. and -4.6e18. *)
  check (float 1e4) "int64 max view" 9.2233720368547758e18 (as_float "9223372036854775807");
  check
    (float 1e4)
    "u64 view keeps magnitude"
    1.8446744073709552e19
    (as_float "18446744073709551615");
  check (float 1e3) "2^62 view" 4.6116860184273879e18 (as_float "4611686018427387905")
;;

let mutable_doc () =
  let d = Yyjson.Mutable.create () in
  let n = Yyjson.Mutable.sint d 42 in
  check_raises
    "get_string on a number raises instead of segfaulting"
    (Failure "Yyjson.Mutable.get_string: value is not a string")
    (fun () -> ignore (Yyjson.Mutable.get_string d n));
  let s = Yyjson.Mutable.string d "a\000b" in
  check string "mutable string keeps NUL" "a\000b" (Yyjson.Mutable.get_string d s);
  Yyjson.Mutable.free d;
  (* Explicit cleanup is idempotent, so a user's eager free and the custom
     block finalizer cannot double-free the arena. *)
  Yyjson.Mutable.free d;
  check_raises "use after free" Yyjson.Mutable.Doc_is_null (fun () ->
    ignore (Yyjson.Mutable.get_string d s))
;;

let mutable_integer_roundtrip () =
  let d = Yyjson.Mutable.create () in
  let root = Yyjson.Mutable.create_arr d in
  let values =
    [ Yyjson.Mutable.sint64 d Int64.min_value
    ; Yyjson.Mutable.sint64 d Int64.max_value
    ; Yyjson.Mutable.uint64 d Int64.minus_one
    ]
  in
  List.iter values ~f:(fun value ->
    check bool "append" true (Yyjson.Mutable.arr_add d root value));
  Yyjson.Mutable.doc_set_root d root;
  check
    string
    "exact signed and unsigned values"
    "[-9223372036854775808,9223372036854775807,18446744073709551615]"
    (Yyjson.Mutable.to_string d);
  Yyjson.Mutable.free d
;;

let mutable_finalizer_stress () =
  (* Documents deliberately fall out of scope without [free]. The custom
     block finalizer must reclaim each arena; repeated major collections also
     exercise coexistence with eagerly freed documents from the other tests. *)
  for i = 1 to 100_000 do
    let d = Yyjson.Mutable.create () in
    let root = Yyjson.Mutable.string d "arena-owned" in
    Yyjson.Mutable.doc_set_root d root;
    if i % 1_000 = 0 then Stdlib.Gc.full_major ()
  done;
  Stdlib.Gc.full_major ()
;;

let scalars () =
  let v s = value_of_doc (of_string s) in
  let is_typ t x =
    match typ (v x), t with
    | Str, `Str | Num, `Num | Bool, `Bool | Null, `Null | Arr, `Arr | Obj, `Obj -> true
    | _ -> false
  in
  check (option bool) "true" (Some true) (bool_value (v "true"));
  check (option bool) "false" (Some false) (bool_value (v "false"));
  check (option bool) "a number is not a bool" None (bool_value (v "1"));
  check (option (Alcotest.float 1e-9)) "real" (Some 3.5) (float_value (v "3.5"));
  (* An integer is a JSON number; "type": "number" accepts it. *)
  check (option (Alcotest.float 1e-9)) "integer as number" (Some 3.) (float_value (v "3"));
  check
    (option (Alcotest.float 1e5))
    "u64 as number"
    (Some 1.8446744073709552e19)
    (float_value (v "18446744073709551615"));
  check (option (Alcotest.float 1e-9)) "a string is not a number" None (float_value (v {|"x"|}));
  check bool "typ string" true (is_typ `Str {|"x"|});
  check bool "typ number" true (is_typ `Num "1");
  check bool "typ bool" true (is_typ `Bool "true");
  check bool "typ null" true (is_typ `Null "null");
  check bool "typ array" true (is_typ `Arr "[]");
  check bool "typ object" true (is_typ `Obj "{}")
;;

let ordered_lookup () =
  let doc = of_string {|{"a":1,"b":2,"c":3,"d":4}|} in
  let root = value_of_doc doc in
  let c = Option.value_exn (obj_cursor root) in
  let get k = Option.bind (cursor_get c k) ~f:int64_value in
  check (option int64) "in order" (Some 1L) (get "a");
  check (option int64) "skips ahead" (Some 3L) (get "c");
  (* Out of order: the scan wraps around rather than missing the key. *)
  check (option int64) "wraps backwards" (Some 2L) (get "b");
  check (option int64) "forwards again" (Some 4L) (get "d");
  check (option int64) "absent key" None (get "zz");
  (* A miss must leave the cursor usable. *)
  check (option int64) "usable after a miss" (Some 1L) (get "a");
  let not_obj = Option.value_exn (obj_get root "a") in
  check bool "cursor on a non-object" true (Option.is_none (obj_cursor not_obj))
;;

let array_stepping () =
  let v s = value_of_doc (of_string s) in
  let flat = v "[10,20,30]" in
  check (option int) "length" (Some 3) (arr_length flat);
  check
    (option int64)
    "fold sums"
    (Some 60L)
    (arr_fold flat ~init:0L ~f:(fun acc x ->
       Int64.( + ) acc (Option.value_exn (int64_value x))));
  check
    (option (list int64))
    "fold visits in order"
    (Some [ 30L; 20L; 10L ])
    (arr_fold flat ~init:[] ~f:(fun acc x -> Option.value_exn (int64_value x) :: acc));
  let empty = v "[]" in
  check (option int) "empty length" (Some 0) (arr_length empty);
  check (option int64) "empty fold" (Some 0L) (arr_fold empty ~init:0L ~f:(fun a _ -> a));
  (* Non-flat arrays: stepping must follow the container offset, which is
     where indexed access would degrade to a linear search. *)
  let nested = v "[[1,2],[3],[4,5,6]]" in
  check
    (option (list int))
    "steps over nested containers"
    (Some [ 3; 1; 2 ])
    (arr_fold nested ~init:[] ~f:(fun acc x -> Option.value_exn (arr_length x) :: acc));
  check (option int) "not an array" None (arr_length (v {|{"x":1}|}));
  let cursor = Option.value_exn (arr_cursor flat) in
  check int "cursor starts with every element" 3 (arr_remaining cursor);
  let next c = Option.bind (arr_cursor_next c) ~f:int64_value in
  check (option int64) "cursor first" (Some 10L) (next cursor);
  check (option int64) "cursor second" (Some 20L) (next cursor);
  check int "cursor counts down" 1 (arr_remaining cursor);
  check (option int64) "cursor last" (Some 30L) (next cursor);
  check (option int64) "cursor exhausted" None (next cursor);
  (* Asking again must not step past the end. *)
  check (option int64) "cursor stays exhausted" None (next cursor);
  check int "exhausted cursor has none left" 0 (arr_remaining cursor);
  let empty_cursor = Option.value_exn (arr_cursor empty) in
  check int "empty cursor" 0 (arr_remaining empty_cursor);
  check (option int64) "empty cursor yields nothing" None (next empty_cursor);
  let nested_cursor = Option.value_exn (arr_cursor nested) in
  (* Stepped one [let] at a time: [List.init] calls its function from the
     last index down, which would read the elements in reverse. *)
  let length () = Option.bind (arr_cursor_next nested_cursor) ~f:arr_length in
  let first = length () in
  let second = length () in
  let third = length () in
  check
    (list (option int))
    "cursor steps over nested containers"
    [ Some 2; Some 1; Some 3 ]
    [ first; second; third ];
  check (option int64) "get" (Some 20L) (Option.bind (arr_get flat 1) ~f:int64_value);
  check bool "get past the end" true (Option.is_none (arr_get flat 3));
  check bool "get before the start" true (Option.is_none (arr_get flat (-1)));
  check bool "get on an empty array" true (Option.is_none (arr_get empty 0));
  check
    (option int)
    "get past nested containers"
    (Some 3)
    (Option.bind (arr_get nested 2) ~f:arr_length);
  check bool "get on a non-array" true (Option.is_none (arr_get (v {|{"x":1}|}) 0));
  check bool "cursor on a non-array" true (Option.is_none (arr_cursor (v {|{"x":1}|})))
;;

let object_stepping () =
  let v s = value_of_doc (of_string s) in
  let keys o = Option.map (obj_fold o ~init:[] ~f:(fun acc k _ -> k :: acc)) ~f:List.rev in
  let o = v {|{"a":1,"b":2,"c":3}|} in
  check (option int) "length" (Some 3) (obj_length o);
  check (option (list string)) "names in document order" (Some [ "a"; "b"; "c" ]) (keys o);
  check
    (option int64)
    "values"
    (Some 6L)
    (obj_fold o ~init:0L ~f:(fun acc _ x ->
       Int64.( + ) acc (Option.value_exn (int64_value x))));
  check (option int) "empty object" (Some 0) (obj_length (v "{}"));
  check (option int) "not an object" None (obj_length (v "[]"));
  (* The step must skip a nested container, not descend into it. *)
  let nested = v {|{"a":{"x":1,"y":2},"b":[1,2,3],"c":9}|} in
  check
    (option (list string))
    "steps over nested containers"
    (Some [ "a"; "b"; "c" ])
    (keys nested);
  (* Keys are length-correct, like every other string the binding returns. *)
  let nul = v "{\"a\\u0000b\":1}" in
  check (option (list string)) "NUL in a key" (Some [ "a\000b" ]) (keys nul)
;;

(* The positional readers: the element, or the sentinel, and nothing allocated
   on the way. They must agree with the general readers on what they accept. *)
let positional () =
  let doc = of_string {|["new",64000.5,10,"x",null,[1]]|} in
  let level = value_of_doc doc in
  let nan_at ~length i = Float.is_nan (float_at level ~length i) in
  check (Alcotest.float 0.) "real" 64000.5 (float_at level ~length:6 1);
  check (Alcotest.float 0.) "integer" 10. (float_at level ~length:6 2);
  check bool "a string is not a number" true (nan_at ~length:6 0);
  check bool "null is not a number" true (nan_at ~length:6 4);
  check bool "an array is not a number" true (nan_at ~length:6 5);
  check bool "another length" true (nan_at ~length:3 1);
  check bool "out of range" true (nan_at ~length:6 6);
  check bool "negative index" true (nan_at ~length:6 (-1));
  check bool "not an array" true (Float.is_nan (float_at (value_of_doc (of_string "1.5")) ~length:1 0));
  check (option string) "string" (Some "new") (string_at level ~length:6 0);
  check (option string) "a number is not a string" None (string_at level ~length:6 1);
  check (option string) "another length" None (string_at level ~length:5 0);
  check (option string) "out of range" None (string_at level ~length:6 6);
  let words f =
    let before = Stdlib.Gc.minor_words () in
    for _ = 1 to 1000 do ignore (Sys.opaque_identity (f ())) done;
    Int.of_float (Stdlib.Gc.minor_words () -. before) / 1000
  in
  check int "float_at allocates nothing" 0 (words (fun () -> Float.is_nan (float_at level ~length:6 1)));
  free_doc doc;
  check bool "a freed document is not read" true (Float.is_nan (float_at level ~length:6 1))
;;

let basic =
  [ test_case "version" `Quick version
  ; test_case "direct object lookup" `Quick object_lookup
  ; test_case "read flag mapping" `Quick read_flags
  ; test_case "raw view" `Quick raw_view
  ; test_case "embedded NUL" `Quick embedded_nul
  ; test_case "integer range" `Quick integers
  ; test_case "mutable doc" `Quick mutable_doc
  ; test_case "mutable 64-bit integers" `Quick mutable_integer_roundtrip
  ; test_case "mutable finalizer stress" `Slow mutable_finalizer_stress
  ; test_case "scalar accessors" `Quick scalars
  ; test_case "ordered lookup" `Quick ordered_lookup
  ; test_case "array stepping" `Quick array_stepping
  ; test_case "object stepping" `Quick object_stepping
  ; test_case "positional readers" `Quick positional
  ; equal_int64 [ "8499394102736"; "8499394110956" ]
  ]
;;


let () = run "yyjson" [ "basic", basic ]
