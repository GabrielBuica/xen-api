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

(** The vGPU types that a host's GPUs support: read from each vendor's
    configuration files, and kept as VGPU_type rows in the database.

    This interface lists what other modules and the unit tests use, and nothing
    more. *)

(** What tells one vGPU type from another, by implementation. *)
module Identifier : sig
  type nvidia_id = {
      pdev_id: int
    ; psubdev_id: int option
    ; vdev_id: int
    ; vsubdev_id: int
    ; sriov: bool
    ; vclass: string
  }

  type gvt_g_id = {
      pdev_id: int
    ; low_gm_sz: int64
    ; high_gm_sz: int64
    ; fence_sz: int64
  }

  type mxgpu_id = {pdev_id: int; framebufferbytes: int64}

  type t =
    | Passthrough
    | Nvidia of nvidia_id
    | GVT_g of gvt_g_id
    | MxGPU of mxgpu_id

  val to_string : t -> string
  (** [to_string id] is a string unique to [id], stored in a VGPU_type's
      [identifier] field to find the row of a type that already exists. *)
end

(** A vGPU type as read from a configuration file, before it has a row. *)
type vgpu_type = {
    vendor_name: string
  ; model_name: string
  ; framebuffer_size: int64
  ; max_heads: int64
  ; max_resolution_x: int64
  ; max_resolution_y: int64
  ; size: int64
  ; internal_config: (string * string) list
  ; identifier: Identifier.t
  ; experimental: bool
  ; compatible_model_names_in_vm: string list
  ; compatible_model_names_on_pgpu: string list
  ; partition_slices: int64 option
        (** how many slices of a partitioned card one partition for this type
            is made of; [None] when the type is not partition-backed *)
  ; partition_max_vgpus: int64 option
        (** how many vGPUs of this type can share one partition; [None] when
            the manifest does not say *)
}

val passthrough_gpu : vgpu_type
(** The type of a vGPU that passes a whole GPU through to its VM. *)

val partition_slices :
  __context:Context.t -> self:[`VGPU_type] API.Ref.t -> int64 option
(** [partition_slices ~__context ~self] is how many slices of a partitioned
    card one partition for the vGPU type [self] is made of, or [None] if the
    manifest gives none. It is not free capacity. *)

val partition_max_vgpus :
  __context:Context.t -> self:[`VGPU_type] API.Ref.t -> int64 option
(** [partition_max_vgpus ~__context ~self] is how many vGPUs of the type
    [self] can share one partition, or [None] if the manifest gives none. *)

val is_mig_backed : __context:Context.t -> self:[`VGPU_type] API.Ref.t -> bool
(** [is_mig_backed ~__context ~self] is true when vGPUs of the type [self] run
    on a partition of a card rather than on the whole card. *)

val create :
     __context:Context.t
  -> vendor_name:string
  -> model_name:string
  -> framebuffer_size:int64
  -> max_heads:int64
  -> max_resolution_x:int64
  -> max_resolution_y:int64
  -> size:int64
  -> internal_config:(string * string) list
  -> implementation:[< `gvt_g | `mxgpu | `nvidia | `nvidia_sriov | `passthrough]
  -> identifier:string
  -> uuid:string
  -> experimental:bool
  -> compatible_model_names_in_vm:'a list
  -> compatible_model_names_on_pgpu:'b list
  -> partition_slices:int64 option
  -> partition_max_vgpus:int64 option
  -> [`VGPU_type] Ref.t
(** [create ...] adds a VGPU_type row with these fields, and returns it. *)

val kept_first :
     supported_on:('a -> 'b list)
  -> (([< Ref.all] as 'c) Ref.t * 'a) list
  -> ('c Ref.t * 'a) list
(** [kept_first ~supported_on rows] orders rows of one identifier as both the
    GPU syncs' lookup and the database GC's merge take them: a row that a PGPU
    lists ([supported_on] is not empty) before one that none lists; then the
    smallest reference. Later versions must keep the order, as hosts on two
    versions share the rows. *)

val find_or_create : __context:Context.t -> vgpu_type -> [`VGPU_type] API.Ref.t
(** [find_or_create ~__context t] is the row of the type [t], found by its
    identifier and updated with [t]'s fields, or a new row. *)

(** NVIDIA's vGPU types, read from the driver's vGPU configuration file. *)
module Vendor_nvidia : sig
  type vgpu_conf = {
      identifier: Identifier.nvidia_id
    ; framebufferlength: int64
    ; num_heads: int64
    ; max_instance: int64
    ; max_x: int64
    ; max_y: int64
    ; file_path: string
    ; type_id: string
    ; type_name: string  (** the name that the configuration file gives *)
    ; compatible_model_names_in_vm: string list
    ; compatible_model_names_on_pgpu: string list
    ; partition_slices: int64 option
    ; partition_max_vgpus: int64 option
  }

  type gpu = {device_id: int; subsys_id: int}

  val host_driver_supports_multi_vgpu :
    host_driver_version:string -> supported_versions:string list -> bool
  (** [host_driver_supports_multi_vgpu ~host_driver_version
      ~supported_versions] is true when [host_driver_version] is one of
      [supported_versions], or later than the first of them that ends in
      ["+"]; false if any of the versions cannot be read. *)

  val read_whitelist : whitelist:string -> id:gpu -> vgpu_conf list
  (** [read_whitelist ~whitelist ~id] is the types that the file [whitelist]
      gives for the GPU [id]; none if the file cannot be read. *)

  val model_name_of :
    vsubdev_id:int -> type_name:string -> string option -> string
  (** [model_name_of ~vsubdev_id ~type_name pci_name] is the model name of a
      type with subsystem id [vsubdev_id]: [pci_name], the PCI-id database's
      name for it, unless the database gives none, an empty one, or libpci's
      placeholder ["Device <vsubdev_id>"]; then [type_name], the name that the
      configuration file gives the type, if that is not empty. *)
end

(** Intel's GVT-g vGPU types, read from a whitelist file. *)
module Vendor_intel : sig
  type vgpu_conf = {
      identifier: Identifier.gvt_g_id
    ; experimental: bool
    ; model_name: string
    ; framebufferlength: int64
    ; num_heads: int64
    ; max_x: int64
    ; max_y: int64
  }

  val read_whitelist_line : line:string -> vgpu_conf option

  val read_whitelist : whitelist:string -> id:int -> vgpu_conf list
end

(** AMD's MxGPU vGPU types, read from a whitelist file. *)
module Vendor_amd : sig
  type vgpu_conf = {
      identifier: Identifier.mxgpu_id
    ; experimental: bool
    ; model_name: string
    ; vgpus_per_pgpu: int64
  }

  val read_whitelist_line : line:string -> vgpu_conf option

  val read_whitelist : whitelist:string -> id:int -> vgpu_conf list
end

module Nvidia : sig val vendor_id : int end

module Nvidia_compat : sig
  val create_compat_config_file : Context.t -> unit
  (** When the host's NVIDIA driver cannot run vGPUs of several types on one
      GPU, records in the internal config of each type that the host's NVIDIA
      configuration directory describes the path of its file there. *)
end

val find_or_create_supported_types :
     __context:Context.t
  -> pci:[`PCI] API.Ref.t
  -> is_system_display_device:bool
  -> is_host_display_enabled:bool
  -> is_pci_hidden:bool
  -> [`VGPU_type] API.Ref.t list
(** [find_or_create_supported_types ~__context ~pci ...] is the rows of the
    vGPU types that the GPU [pci] supports, by its vendor, creating any that do
    not exist yet. *)

val requires_passthrough :
  __context:Context.t -> self:[`VGPU_type] API.Ref.t -> [> `PF | `VF] option
(** [requires_passthrough ~__context ~self] is [Some `PF] when a vGPU of type
    [self] needs a whole device passed through, [Some `VF] when it needs an
    SR-IOV virtual function, and [None] otherwise. *)

val assert_not_legacy :
  __context:Context.t -> self:[`VGPU_type] API.Ref.t -> unit
(** Raises [VGPU_TYPE_NO_LONGER_SUPPORTED] if [self] is a GVT-g type and this
    host no longer supports GVT-g. *)
