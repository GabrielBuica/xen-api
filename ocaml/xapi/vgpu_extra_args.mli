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

(** The arguments that an administrator may put in a VGPU's [extra_args].

    xapi passes [extra_args] to the vGPU daemon as part of one comma-separated
    [--device] option, so each comma in it starts a new sub-option of the
    daemon. The value is therefore read as a list of [key=value] arguments
    separated by commas, and each argument must be on the allow-list below.

    The allow-list is source: extending it is a code change, with its review.

    This module is pure: it reads no database and needs no context. *)

val allowed : (string * string list) list
(** Each key that may be set, with the values it may take *)

val instance_id_key : string
(** The key of the GPU-instance id that a start adds for a VGPU booked on a
    GPU partition. Only the booking may set it, never an administrator *)

val max_length : int
(** The longest [extra_args] accepted, in bytes *)

type refusal =
  | Too_long of int  (** The length of the value, above [max_length] *)
  | Malformed of string  (** An argument that is not [key=value] *)
  | Reserved_key of string  (** [instance_id_key], set by an administrator *)
  | Unknown_key of string  (** A key that is not on the allow-list *)
  | Value_not_allowed of string * string  (** A key and its refused value *)
  | Duplicate_key of string  (** A key given more than once *)

val parse : string -> ((string * string) list, refusal) result
(** [parse extra_args] is the arguments in [extra_args], in order, or the
    first reason to refuse it. The empty string is no arguments. *)

val key_of_refusal : refusal -> string
(** The key, or the argument, that the refusal names; empty for [Too_long] *)

val string_of_refusal : refusal -> string
(** The refusal in words, for an error or a log *)
