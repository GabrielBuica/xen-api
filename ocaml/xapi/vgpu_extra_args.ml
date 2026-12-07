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

(* The vGPU plugin parameters that NVIDIA documents for XenServer. disable_vnc
   is also what lets a Linux guest create compute instances inside its own GPU
   instance *)
let allowed =
  let switch = ["0"; "1"] in
  [
    ("disable_vnc", switch)
  ; ("enable_uvm", switch)
  ; ("enable_debugging", switch)
  ; ("enable_profiling", switch)
  ; ("frame_rate_limiter", switch)
  ]

let instance_id_key = "mig-gpu-instance-id"

let max_length = 1024

type refusal =
  | Too_long of int
  | Malformed of string
  | Reserved_key of string
  | Unknown_key of string
  | Value_not_allowed of string * string
  | Duplicate_key of string

let ( let* ) = Result.bind

let argument seen arg =
  match String.index_opt arg '=' with
  | None ->
      if String.equal arg instance_id_key then
        Error (Reserved_key arg)
      else
        Error (Malformed arg)
  | Some i -> (
      let key = String.sub arg 0 i in
      let value = String.sub arg (i + 1) (String.length arg - i - 1) in
      if String.equal key instance_id_key then
        Error (Reserved_key key)
      else
        match List.assoc_opt key allowed with
        | None ->
            Error (Unknown_key key)
        | Some _ when List.mem_assoc key seen ->
            Error (Duplicate_key key)
        | Some values when not (List.mem value values) ->
            Error (Value_not_allowed (key, value))
        | Some _ ->
            Ok ((key, value) :: seen)
    )

let parse extra_args =
  let length = String.length extra_args in
  if length > max_length then
    Error (Too_long length)
  else if length = 0 then
    Ok []
  else
    let* args =
      String.split_on_char ',' extra_args
      |> List.fold_left
           (fun seen arg ->
             let* seen = seen in
             argument seen arg
           )
           (Ok [])
    in
    Ok (List.rev args)

let key_of_refusal = function
  | Too_long _ ->
      ""
  | Malformed arg ->
      arg
  | Reserved_key key
  | Unknown_key key
  | Value_not_allowed (key, _)
  | Duplicate_key key ->
      key

let string_of_refusal = function
  | Too_long length ->
      Printf.sprintf "the extra_args are %d bytes long; at most %d are allowed"
        length max_length
  | Malformed "" ->
      "an argument is empty; arguments are key=value, separated by commas"
  | Malformed arg ->
      Printf.sprintf
        "the argument %S is not key=value; arguments are separated by commas"
        arg
  | Reserved_key key ->
      Printf.sprintf
        "%s is set by the GPU partition that the VGPU is booked on, never in \
         extra_args"
        key
  | Unknown_key key when List.mem_assoc (String.trim key) allowed ->
      Printf.sprintf
        "the key %S has spaces around it; arguments are key=value, separated \
         by commas with no spaces"
        key
  | Unknown_key key ->
      Printf.sprintf "the key %S is not allowed; the allowed keys are %s" key
        (String.concat ", " (List.map fst allowed))
  | Value_not_allowed (key, value) ->
      let values = List.assoc_opt key allowed |> Option.value ~default:[] in
      Printf.sprintf "the value %S is not allowed for %s; it may be %s" value
        key
        (String.concat " or " values)
  | Duplicate_key key ->
      Printf.sprintf "the key %s is given more than once" key
