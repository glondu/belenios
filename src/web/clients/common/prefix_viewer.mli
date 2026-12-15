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

open Js_of_ocaml_tyxml

(** An input field that shows information about what is typed in it *)

type 'a t = {
  placeholder : string;
  lookup : string -> 'a Lwt.t;  (** called with the contents of the field *)
  before : 'a -> Html_types.div_content Tyxml_js.Html.elt list;
      (** shown before the field *)
  after : 'a -> Html_types.div_content Tyxml_js.Html.elt list;
      (** shown after the field *)
}

val make : 'a t -> [> Html_types.div ] Tyxml_js.Html.elt
