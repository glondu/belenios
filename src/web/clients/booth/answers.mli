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

(** The part of a question where the voter enters an answer. *)

open Js_of_ocaml_tyxml.Tyxml_js.Html
open Booth_model

type t = {
  contents : Html_types.div_content_fun elt;
  get : unit -> Answer.result;
  set_alerts : int list -> unit;
      (** Highlight the given candidates, and no other one. *)
  update_layout : unit -> unit;
      (** Must be called when [Ui.is_narrow] has changed. *)
}

val make :
  language:Ui.language ->
  index:int ->
  on_change:(unit -> unit) ->
  Answer.question ->
  t
(** [index] is the one of the question. *)
