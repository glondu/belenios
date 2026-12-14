(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2026-2026 Inria                                           *)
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

(** The page where the voter reviews a ballot before submitting it. *)

open Js_of_ocaml_tyxml.Tyxml_js.Html
open Belenios
open Belenios_js
open Booth_model

type t = {
  contents : Html_types.div_content_fun elt list;
  update_layout : unit -> unit;
      (** Must be called when [Ui.is_narrow] has changed. *)
  show_ballot : Voting.encrypted_ballot -> unit;
      (** Must be called when the ballot has been encrypted. *)
}

val make :
  language:Ui.language ->
  Election.t ->
  Answer.question array ->
  Answer.t array ->
  on_previous:(unit -> unit) ->
  on_next:(unit -> unit) ->
  t
(** [on_next] can only be called after [show_ballot]. *)
