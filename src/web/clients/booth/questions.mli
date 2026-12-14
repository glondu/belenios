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

(** The page where the voter answers to the questions, one at a time. *)

open Js_of_ocaml_tyxml.Tyxml_js.Html
open Booth_model

type t = {
  contents : Html_types.div_content_fun elt list;
  update_layout : unit -> unit;
      (** Must be called when [Ui.is_narrow] has changed. *)
}

val make :
  language:Ui.language ->
  Answer.question array ->
  on_submit:(Answer.t array -> unit) ->
  t
(** [on_submit] is called when there is a valid answer to each question. The
    voter can come back to the contents afterwards: the answers are kept. *)
