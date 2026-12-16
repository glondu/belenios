(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2022-2023 Inria, CNRS                                     *)
(*                                                                        *)
(*  This program is free software: you can redistribute it and/or modify  *)
(*  it under the terms of the GNU Affero General Public License as        *)
(*  published by the Free Software Foundation, either version 3 of the    *)
(*  License, or (at your option) any later version, with the additional   *)
(*  exemption that compiling, linking, and/or using OpenSSL is allowed.   *)
(*                                                                        *)
(*  This program is distributed in the hope that it will be useful, but   *)
(*  WITHOUT ANY WARRANTY; without even the implied warranty of            *)
(*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU     *)
(*  Affero General Public License for more details.                       *)
(*                                                                        *)
(*  You should have received a copy of the GNU Affero General Public      *)
(*  License along with this program.  If not, see                         *)
(*  <http://www.gnu.org/licenses/>.                                       *)
(**************************************************************************)

open Js_of_ocaml_tyxml.Tyxml_js
open Belenios
open Belenios_web_api

val get_shuffles : uuid -> shuffles option Lwt.t

val get_acknowledgements : uuid -> (string * bool) list Lwt.t
(** [get_acknowledgements uuid] returns the names of the trustees of the
    (validated) election, and whether they have acknowledged it. *)

val missing_acknowledgements : uuid -> string list Lwt.t
(** [missing_acknowledgements uuid] returns the names of the trustees who have
    not acknowledged the (validated) election. *)

val trustees_content : unit -> Html_types.div_content_fun Html.elt list Lwt.t
