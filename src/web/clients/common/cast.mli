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

open Js_of_ocaml_tyxml
open Belenios
open Belenios_web_api

val post_ballot : uuid -> ballot:json -> (string, cast_error) result Lwt.t

val get_configuration : unit -> configuration Lwt.t
(** Get from the server the configuration needed by the functions below. Raises
    [Failure] with a translated message if this is not possible. *)

val confirmation :
  configuration ->
  Election.t ->
  cast_result ->
  [> `Div | `PCDATA ] Tyxml_js.Html.elt list

val get_confirmation :
  configuration ->
  Election.t ->
  state:string ->
  [> `Div | `PCDATA ] Tyxml_js.Html.elt list Lwt.t
(** Get from the server the result of casting a ballot, after the authentication
    of the voter, and render it. *)
