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

open Lwt.Syntax
open Js_of_ocaml
open Js_of_ocaml_tyxml
open Belenios
open Tyxml_js.Html

type 'a t = {
  placeholder : string;
  lookup : string -> 'a Lwt.t;
  before : 'a -> Html_types.div_content Tyxml_js.Html.elt list;
  after : 'a -> Html_types.div_content Tyxml_js.Html.elt list;
}

let set_content container xs =
  container##.innerHTML := Js.string "";
  List.iter (fun x -> Dom.appendChild container (Tyxml_js.To_dom.of_node x)) xs

let make t =
  let before = div [] in
  let after = div [] in
  let set_container =
    let before_dom = Tyxml_js.To_dom.of_div before in
    let after_dom = Tyxml_js.To_dom.of_div after in
    fun prefix ->
      let@ () = Lwt.async in
      let* x = t.lookup prefix in
      set_content before_dom (t.before x);
      set_content after_dom (t.after x);
      Lwt.return_unit
  in
  set_container "";
  let handler (e : Dom_html.event Js.t) =
    let i =
      Js.coerce_opt e##.target Dom_html.CoerceTo.input (fun _ -> assert false)
    in
    set_container (Js.to_string i##.value);
    false
  in
  let lookup =
    input
      ~a:
        [
          a_oninput handler;
          a_placeholder t.placeholder;
          a_class [ "prefix-input" ];
        ]
      ()
  in
  div [ before; div [ lookup ]; after ]
