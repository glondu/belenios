(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2024-2024 Inria                                           *)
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

open Js_of_ocaml
open Belenios

type stored_private_key = {
  uuid : uuid;
  index : int;
  token : string;
  seed : string;
}
[@@deriving desc]

val seed : string option ref
val refresh : (unit -> unit) ref
val setup_pedersen_notifications : uuid -> token:string -> unit

val make_private_key_input :
  (string -> unit) -> [> Html_types.div ] Js_of_ocaml_tyxml.Tyxml_js.Html.elt
(** [make_private_key_input handler] makes an input to load a private key file,
    whose contents are given to [handler]. *)

val load_and_check_private_key :
  ('a, 'b) group -> 'a -> #Dom.node Js.t -> (unit -> unit) -> unit
