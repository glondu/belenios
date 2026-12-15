(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2012-2022 Inria                                           *)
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

(** Parts of pages shared by the server and the clients *)

module type BASE = sig
  module Xml : Xml_sigs.NoWrap
  module Svg : Svg_sigs.Make(Xml).T
  module Html : Html_sigs.Make(Xml)(Svg).T

  val uris : Belenios_web_api.configuration_uris
end

module Make (Base : BASE) : sig
  open Base.Html

  val footer_fragment :
    (module I18n.GETTEXT) ->
    ?administer:([> `A of [> Html_types.txt ] | `PCDATA | `Span ] as 'a) elt ->
    ?footer:'a elt ->
    ?extra_footer:'a elt ->
    restricted_mode:bool ->
    unit ->
    'a elt list

  val lang_box : (module I18n.GETTEXT) -> [> Html_types.div ] elt Lwt.t

  val base_body :
    (module I18n.GETTEXT) ->
    full_title:[< Html_types.h1_content_fun ] elt ->
    content:[< Html_types.div_content_fun ] elt list_wrap ->
    ?administer:([< Html_types.div_content_fun > `A `PCDATA `Span ] as 'a) elt ->
    ?login_box:([< Html_types.div_content_fun > `Div `PCDATA ] as 'b) elt ->
    ?warning:'b elt ->
    ?lang_box:[< Html_types.div_content_fun > `Div `PCDATA ] elt ->
    ?footer:'a elt ->
    ?extra_footer:'a elt ->
    ?sticky_footer:[< Html_types.div_content_fun ] elt ->
    ?restricted_mode:bool ->
    unit ->
    [> `Div | `PCDATA ] elt list

  val markup : string -> [> Html_types.span ] elt

  val confirmation_fragment :
    (module I18n.GETTEXT) ->
    snippet:([> Html_types.div ] as 'a) elt ->
    progress:'a elt ->
    Belenios.Election.t ->
    (Belenios_web_api.confirmation, Belenios.cast_error) result ->
    'a elt list
end
