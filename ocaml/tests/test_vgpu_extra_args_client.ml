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

(* VGPU.set_extra_args through the whole server: the generated dispatch, the
   message forwarding and the implementation, and the xe record field that
   vgpu-param-set uses.

   The comment above a case names a fault that compiles and turns the case
   red. *)

let setup () =
  let __context = Test_common.make_test_database () in
  let rpc, session_id = Test_client.make_client_params ~__context in
  let vgpu = Test_common.make_vgpu ~__context ~extra_args:"disable_vnc=0" () in
  (rpc, session_id, vgpu)

let get ~rpc ~session_id vgpu =
  Client.Client.VGPU.get_extra_args ~rpc ~session_id ~self:vgpu

let refused name f =
  match f () with
  | () ->
      Alcotest.failf "%s: the value was accepted" name
  | exception Api_errors.Server_error (code, _) ->
      Alcotest.(check string) name Api_errors.vgpu_extra_args_not_allowed code

(* Fault: the call is not dispatched to the check, so a refused value is
   stored; or an allowed one is not *)
let test_the_api_call_checks () =
  let rpc, session_id, vgpu = setup () in
  Client.Client.VGPU.set_extra_args ~rpc ~session_id ~self:vgpu
    ~value:"disable_vnc=1" ;
  Alcotest.(check string) "stored" "disable_vnc=1" (get ~rpc ~session_id vgpu) ;
  refused "foo=bar" (fun () ->
      Client.Client.VGPU.set_extra_args ~rpc ~session_id ~self:vgpu
        ~value:"foo=bar"
  ) ;
  Alcotest.(check string) "kept" "disable_vnc=1" (get ~rpc ~session_id vgpu)

let extra_args_field ~rpc ~session_id vgpu =
  (Records.vgpu_record rpc session_id vgpu).Records.fields
  |> List.find (fun f -> String.equal f.Records.name "extra_args")

(* Fault: xe vgpu-param-set extra_args= stops working once the field is no
   longer RW, or it bypasses the check *)
let test_the_xe_field_sets_and_checks () =
  let rpc, session_id, vgpu = setup () in
  let field = extra_args_field ~rpc ~session_id vgpu in
  let set =
    match field.Records.set with
    | Some set ->
        set
    | None ->
        Alcotest.fail "extra_args is not settable from xe"
  in
  set "disable_vnc=1" ;
  Alcotest.(check string) "stored" "disable_vnc=1" (get ~rpc ~session_id vgpu) ;
  refused "a comma" (fun () -> set "disable_vnc=1,0") ;
  Alcotest.(check string) "kept" "disable_vnc=1" (get ~rpc ~session_id vgpu)

let test =
  [
    ("the API call checks", `Quick, test_the_api_call_checks)
  ; ("the xe field sets and checks", `Quick, test_the_xe_field_sets_and_checks)
  ]
