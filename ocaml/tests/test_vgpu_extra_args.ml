(*
 * Copyright (C) Cloud Software Group
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published
 * by the Free Software Foundation; version 2.1 only. with the special
 * exception on linking described in file LICENSE.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *)

(* The allow-list of a VGPU's extra_args: the parser, the refusal when they are
   set, and what becomes of values stored before the allow-list existed.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module E = Vgpu_extra_args

let refusal =
  let pp ppf r =
    Fmt.pf ppf "%s (%s)" (E.string_of_refusal r) (E.key_of_refusal r)
  in
  Alcotest.testable pp ( = )

let parsed = Alcotest.(result (list (pair string string)) refusal)

let check_parse name expected extra_args =
  Alcotest.check parsed name expected (E.parse extra_args)

(* {2 The parser} *)

(* Fault: an empty value, the default of every VGPU, is refused *)
let test_empty_is_accepted () = check_parse "no arguments" (Ok []) ""

(* Fault: the key that lets a Linux guest make its own compute instances is
   not on the list *)
let test_disable_vnc_is_accepted () =
  check_parse "disable_vnc" (Ok [("disable_vnc", "1")]) "disable_vnc=1"

(* Fault: only the first key of the list is accepted *)
let test_every_allowed_key_is_accepted () =
  List.iter
    (fun (key, values) ->
      List.iter
        (fun value ->
          let arg = key ^ "=" ^ value in
          check_parse arg (Ok [(key, value)]) arg
        )
        values
    )
    E.allowed

(* Fault: the arguments are reordered, or only the first is kept *)
let test_several_keys_are_accepted_in_order () =
  check_parse "two keys"
    (Ok [("disable_vnc", "1"); ("enable_uvm", "1")])
    "disable_vnc=1,enable_uvm=1"

(* Fault: a comma inside a value is taken as part of the value, so it reaches
   the vGPU daemon as a sub-option of its own *)
let test_a_comma_in_a_value_is_refused () =
  check_parse "comma" (Error (E.Malformed "0")) "disable_vnc=1,0" ;
  check_parse "comma and option" (Error (E.Unknown_key "vnc_port"))
    "disable_vnc=1,vnc_port=1"

(* Fault: the refusal does not say which key it refused *)
let test_an_unknown_key_is_refused_naming_it () =
  let r = E.parse "disable_vnc=1,foo=bar" in
  Alcotest.check parsed "unknown" (Error (E.Unknown_key "foo")) r ;
  match r with
  | Error r ->
      Alcotest.(check string) "the key" "foo" (E.key_of_refusal r) ;
      Alcotest.(check bool)
        "the words name it" true
        (Astring.String.is_infix ~affix:"\"foo\"" (E.string_of_refusal r))
  | Ok _ ->
      Alcotest.fail "accepted"

(* Fault: the length is not bounded, or the bound is off by one *)
let test_a_long_value_is_bounded () =
  let at_bound = String.make E.max_length 'a' in
  let over = String.make (E.max_length + 1) 'a' in
  Alcotest.check parsed "at the bound, refused for its content"
    (Error (E.Malformed at_bound)) (E.parse at_bound) ;
  Alcotest.check parsed "over the bound"
    (Error (E.Too_long (E.max_length + 1)))
    (E.parse over) ;
  Alcotest.(check string)
    "no key is named" ""
    (E.key_of_refusal (E.Too_long (E.max_length + 1)))

(* Fault: a value outside the key's grammar reaches the vGPU daemon *)
let test_a_value_not_allowed_is_refused () =
  check_parse "value"
    (Error (E.Value_not_allowed ("disable_vnc", "yes")))
    "disable_vnc=yes" ;
  check_parse "empty value"
    (Error (E.Value_not_allowed ("disable_vnc", "")))
    "disable_vnc="

(* Fault: an argument with no '=' is passed on *)
let test_an_argument_without_a_value_is_refused () =
  check_parse "no =" (Error (E.Malformed "disable_vnc")) "disable_vnc"

(* Fault: an empty argument, as from a stray comma, is passed on *)
let test_an_empty_argument_is_refused () =
  check_parse "trailing comma" (Error (E.Malformed "")) "disable_vnc=1," ;
  check_parse "leading comma" (Error (E.Malformed "")) ",disable_vnc=1" ;
  check_parse "a lone comma" (Error (E.Malformed "")) ","

(* Fault: whitespace around a key slips past the comparison, or the refusal
   says that an allowed key is not allowed *)
let test_whitespace_is_refused () =
  check_parse "space" (Error (E.Unknown_key " disable_vnc")) " disable_vnc=1" ;
  Alcotest.(check bool)
    "the words point at the space" true
    (Astring.String.is_infix ~affix:"spaces"
       (E.string_of_refusal (E.Unknown_key " disable_vnc"))
    ) ;
  Alcotest.(check bool)
    "a key that is really unknown is not told about spaces" false
    (Astring.String.is_infix ~affix:"spaces"
       (E.string_of_refusal (E.Unknown_key " foo"))
    )

(* Fault: a key given twice reaches the daemon, which keeps one of them *)
let test_a_duplicate_key_is_refused () =
  check_parse "twice" (Error (E.Duplicate_key "disable_vnc"))
    "disable_vnc=1,disable_vnc=0"

(* Fault: an administrator can name the GPU instance that only the partition
   booking chooses *)
let test_the_instance_id_key_is_reserved () =
  check_parse "with a value" (Error (E.Reserved_key E.instance_id_key))
    (E.instance_id_key ^ "=3") ;
  check_parse "alone" (Error (E.Reserved_key E.instance_id_key))
    E.instance_id_key ;
  Alcotest.(check string)
    "the key the start sets" "mig-gpu-instance-id" E.instance_id_key

(* {2 The refusal when the value is set} *)

let make_vgpu ?extra_args ~__context () =
  Test_common.make_vgpu ~__context ?extra_args ()

(* Fault: an accepted value is not stored *)
let test_set_stores_an_allowed_value () =
  let __context = Test_common.make_test_database () in
  let self = make_vgpu ~__context () in
  Xapi_vgpu.set_extra_args ~__context ~self ~value:"disable_vnc=1" ;
  Alcotest.(check string)
    "stored" "disable_vnc=1"
    (Db.VGPU.get_extra_args ~__context ~self) ;
  Xapi_vgpu.set_extra_args ~__context ~self ~value:"" ;
  Alcotest.(check string) "cleared" "" (Db.VGPU.get_extra_args ~__context ~self)

let refused_with ~self ~key f =
  match f () with
  | () ->
      Alcotest.fail "the value was accepted"
  | exception Api_errors.Server_error (code, params) -> (
      Alcotest.(check string)
        "the error" Api_errors.vgpu_extra_args_not_allowed code ;
      match params with
      | [vgpu; key'; _reason] ->
          Alcotest.(check string) "the VGPU" (Ref.string_of self) vgpu ;
          Alcotest.(check string) "the key" key key'
      | _ ->
          Alcotest.failf "the error has %d parameters, not 3"
            (List.length params)
    )

(* Fault: a refused value is stored anyway, or refused with a borrowed code *)
let test_set_refuses_and_keeps_the_old_value () =
  let __context = Test_common.make_test_database () in
  let self = make_vgpu ~__context ~extra_args:"disable_vnc=1" () in
  List.iter
    (fun (value, key) ->
      refused_with ~self ~key (fun () ->
          Xapi_vgpu.set_extra_args ~__context ~self ~value
      ) ;
      Alcotest.(check string)
        "the old value stays" "disable_vnc=1"
        (Db.VGPU.get_extra_args ~__context ~self)
    )
    [
      ("disable_vnc=1,0", "0")
    ; ("foo=bar", "foo")
    ; ("mig-gpu-instance-id=3", "mig-gpu-instance-id")
    ; (String.make (E.max_length + 1) 'a', "")
    ]

(* {2 Values stored before the allow-list} *)

(* Fault: a value already stored is refused at the start, so the VM does not
   boot; or it is dropped *)
let test_a_stored_value_still_starts () =
  let __context = Test_common.make_test_database () in
  Alcotest.(check string)
    "passed on as it is" "foo=bar"
    (Xapi_gpu_partition.start_extra_args ~__context ~scheduled:Ref.null
       ~resident:Ref.null ~extra_args:"foo=bar"
    )

(* Fault: the VGPUs the allow-list would refuse are not all found, or good
   ones are reported *)
let test_stored_values_not_allowed_are_found () =
  let __context = Test_common.make_test_database () in
  let _ok = make_vgpu ~__context ~extra_args:"disable_vnc=1" () in
  let _empty = make_vgpu ~__context () in
  let bad = make_vgpu ~__context ~extra_args:"foo=bar" () in
  let found = Xapi_vgpu.stored_extra_args_not_allowed ~__context in
  Alcotest.(check (list (pair (Alcotest_comparators.ref ()) refusal)))
    "only the refused one"
    [(bad, E.Unknown_key "foo")]
    found ;
  Xapi_vgpu.warn_on_stored_extra_args ~__context ;
  Alcotest.(check string)
    "and it is left as it is" "foo=bar"
    (Db.VGPU.get_extra_args ~__context ~self:bad)

let test =
  [
    ("an empty value is accepted", `Quick, test_empty_is_accepted)
  ; ("disable_vnc=1 is accepted", `Quick, test_disable_vnc_is_accepted)
  ; ("every allowed key is accepted", `Quick, test_every_allowed_key_is_accepted)
  ; ( "several keys are accepted in order"
    , `Quick
    , test_several_keys_are_accepted_in_order
    )
  ; ("a comma in a value is refused", `Quick, test_a_comma_in_a_value_is_refused)
  ; ( "an unknown key is refused, naming it"
    , `Quick
    , test_an_unknown_key_is_refused_naming_it
    )
  ; ("a long value is bounded", `Quick, test_a_long_value_is_bounded)
  ; ( "a value not allowed is refused"
    , `Quick
    , test_a_value_not_allowed_is_refused
    )
  ; ( "an argument without a value is refused"
    , `Quick
    , test_an_argument_without_a_value_is_refused
    )
  ; ("an empty argument is refused", `Quick, test_an_empty_argument_is_refused)
  ; ("whitespace is refused", `Quick, test_whitespace_is_refused)
  ; ("a duplicate key is refused", `Quick, test_a_duplicate_key_is_refused)
  ; ( "the GPU-instance id key is reserved"
    , `Quick
    , test_the_instance_id_key_is_reserved
    )
  ; ("set stores an allowed value", `Quick, test_set_stores_an_allowed_value)
  ; ( "set refuses, keeping the old value"
    , `Quick
    , test_set_refuses_and_keeps_the_old_value
    )
  ; ("a stored value still starts", `Quick, test_a_stored_value_still_starts)
  ; ( "stored values not allowed are found"
    , `Quick
    , test_stored_values_not_allowed_are_found
    )
  ]
