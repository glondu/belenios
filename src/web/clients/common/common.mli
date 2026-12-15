(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2012-2023 Inria                                           *)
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
open Js_of_ocaml_tyxml

(** {1 Paths relative to the root of the server} *)

val relative_root : string ref
val ( !! ) : string -> string
val ( !/ ) : string -> string
val ( !!! ) : [< Html_types.div ] Tyxml_js.Html.elt -> Dom_html.divElement Js.t

(** {1 Helpers} *)

val document : Dom_html.document Js.t
val ( let&& ) : 'a Js.Opt.t -> ('a -> 'b Js.Opt.t) -> 'b Js.Opt.t
val ( let&&* ) : 'a Js.Opt.t -> ('a -> unit Lwt.t) -> unit Lwt.t
val ( let$ ) : 'a Js.Opt.t -> ('a -> unit) -> unit
val return_unit : unit Js.opt
val alert : string -> unit
val confirm : string -> bool
val prompt : string -> string option

val with_busy : (unit -> 'a Lwt.t) -> 'a Lwt.t
(** Counts the requests in progress, so that automated tests can wait for the
    page to settle. *)

(** {1 Elements identified by their id} *)

val get_textarea : string -> string
val set_textarea : string -> string -> unit
val get_input : string -> string
val get_checked : string -> bool
val get_select : string -> string
val set_content : string -> string -> unit
val scrollIntoViewById : string -> unit Lwt.t

(** {1 Building and replacing contents} *)

val clear_content : #Dom_html.element Js.t -> unit

val replace_contents :
  #Dom_html.element Js.t -> 'a Tyxml_js.Html.elt list -> unit

val show_in :
  #Dom_html.element Js.t ->
  (unit -> 'a Tyxml_js.Html.elt list Lwt.t) ->
  unit Lwt.t

val appendElements : #Dom.node Js.t -> 'a Tyxml_js.Html.elt list -> unit

val lwt_handler :
  (unit -> unit Lwt.t) -> ('a, #Dom_html.event Js.t) Dom_html.event_listener

val a_onclick_lwt : (unit -> unit Lwt.t) -> [> `OnClick ] Tyxml_js.Html.attrib

val input :
  ?a:[< Html_types.input_attrib > `Input_Type ] Tyxml_js.Html.attrib list ->
  ?onchange:(Dom_html.inputElement Js.t -> unit) ->
  ?value:string ->
  [< Html_types.input_type ] ->
  [> Html_types.input ] Tyxml_js.Html.elt * (unit -> string)

val select :
  ?a:[< Html_types.select_attrib ] Tyxml_js.Html.attrib list ->
  ?onchange:(Dom_html.selectElement Js.t -> unit) ->
  ?value:string ->
  [< Html_types.select_content_fun ] Tyxml_js.Html.elt list ->
  [> Html_types.select ] Tyxml_js.Html.elt

val button :
  ?a:[< Html_types.button_attrib > `OnClick ] Tyxml_js.Html.attrib list ->
  string ->
  (unit -> unit Lwt.t) ->
  [> Html_types.button ] Tyxml_js.Html.elt

val button_self :
  ?a:[< Html_types.button_attrib > `OnClick ] Tyxml_js.Html.attrib list ->
  string ->
  (Dom_html.buttonElement Js.t -> unit Lwt.t) ->
  [> Html_types.button ] Tyxml_js.Html.elt

val textarea :
  ?a:[< Html_types.textarea_attrib ] Tyxml_js.Html.attrib list ->
  ?cols:int ->
  ?rows:int ->
  ?placeholder:string ->
  ?onchange:(Dom_html.textAreaElement Js.t -> unit) ->
  string ->
  [> Html_types.textarea ] Tyxml_js.Html.elt * (unit -> string)

val a :
  ?a:[< Html_types.a_attrib ] Tyxml_js.Html.attrib list ->
  href:string ->
  string ->
  [> [> Html_types.txt ] Html_types.a ] Tyxml_js.Html.elt

val a_mailto :
  ?a:[< Html_types.a_attrib ] Tyxml_js.Html.attrib list ->
  recipient:string ->
  subject:string ->
  body:string ->
  string ->
  [> [> Html_types.txt ] Html_types.a ] Tyxml_js.Html.elt

val a_data :
  ?a:[< Html_types.a_attrib > `Download ] Tyxml_js.Html.attrib list ->
  filename:string ->
  mime_type:string ->
  data:string ->
  string ->
  [> [> Html_types.txt ] Html_types.a ] Tyxml_js.Html.elt

(** {1 Pages} *)

val make_login_target : state:string -> string
val compute_prefix : unit -> string
val set_logo : Belenios.Uuid.t -> unit

(** {1 Client configuration, stored in the browser} *)

val get_client_configuration : unit -> Belenios_web_api.client_configuration
val set_client_configuration : Belenios_web_api.client_configuration -> unit
val get_language : unit -> string
val set_lang_in_html : Belenios.Language.t -> unit
