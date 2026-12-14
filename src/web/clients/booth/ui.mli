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

(** Elements shared by the pages of the booth. *)

open Js_of_ocaml
open Js_of_ocaml_tyxml.Tyxml_js.Html
open Belenios

type language = (string * lang_dir) option
(** The language of an election, which can be different from the one of the
    interface. *)

val language_attributes : language -> [> `XML_lang | `Lang | `Dir ] attrib list
val markup : string -> [> Html_types.span ] elt

val nice_button :
  ?classes:string list ->
  ?disabled:bool ->
  ?title:string ->
  ?style:string ->
  [ `Default | `Blue | `White ] ->
  string ->
  (unit -> unit) ->
  [> Html_types.button ] elt

type input

val is_checked : input -> bool
val set_alert : input -> bool -> unit

val choice :
  ?style:string ->
  ?value:string ->
  [ `Checkbox | `Radio ] ->
  id:string ->
  name:string ->
  label:[< Html_types.span_content_fun ] elt ->
  checked:bool ->
  (unit -> unit) ->
  input * [> Html_types.div ] elt
(** A checkbox or a radio button, with a custom appearance. The function is
    called when the user changes it. *)

val set_class : #Dom_html.element Js.t -> string -> bool -> unit

val is_narrow : unit -> bool
(** Whether the layout for small screens must be used, for the elements which
    have one. *)

val grade_color : number_of_grades:int -> int -> string option
(** From green to red, in CSS syntax. *)
