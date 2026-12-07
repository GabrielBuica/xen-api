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

(* The allow-list of a VGPU's extra_args: the parser.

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

(* Fault: whitespace around a key slips past the comparison *)
let test_whitespace_is_refused () =
  check_parse "space" (Error (E.Unknown_key " disable_vnc")) " disable_vnc=1"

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
  ]
