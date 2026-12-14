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

open Js_of_ocaml
open Js_of_ocaml_tyxml
open Tyxml_js.Html
open Belenios

type language = (string * lang_dir) option

let language_attributes = function
  | None -> []
  | Some (lang, dir) ->
      let dir = match dir with `Ltr -> `Ltr | `Rtl -> `Rtl in
      [ a_lang lang; a_dir dir ]

let markup x =
  let module M = Belenios_ui.Markup_light.Make (Tyxml_js) in
  M.markup x

let nice_button ?(classes = []) ?(disabled = false) ?title ?style kind label f =
  let kind =
    match kind with
    | `Default -> "nice-button--default"
    | `Blue -> "nice-button--blue"
    | `White -> "nice-button--white"
  in
  let onclick _ =
    f ();
    false
  in
  let a =
    List.concat
      [
        [ a_class ("nice-button" :: kind :: classes); a_onclick onclick ];
        (if disabled then [ a_disabled () ] else []);
        (match title with None -> [] | Some x -> [ a_title x ]);
        (match style with None -> [] | Some x -> [ a_style x ]);
      ]
  in
  button ~a [ txt label ]

let set_class (e : #Dom_html.element Js.t) name b =
  let name = Js.string name in
  if b then e##.classList##add name else e##.classList##remove name

type input = {
  input : Dom_html.inputElement Js.t;
  container : Dom_html.divElement Js.t;
}

let is_checked x = Js.to_bool x.input##.checked

let set_alert x b =
  set_class x.container "candidate-with-checkbox--with-alert" b

let choice ?style ?value kind ~id ~name ~label:label_ ~checked f =
  let type_, appearance =
    match kind with
    | `Checkbox -> (`Checkbox, "checkbox-appearance")
    | `Radio -> (`Radio, "radio-button-appearance")
  in
  let onchange _ =
    f ();
    true
  in
  let input =
    let a =
      List.concat
        [
          [ a_input_type type_; a_id id; a_name name; a_onchange onchange ];
          (match value with None -> [] | Some x -> [ a_value x ]);
          (if checked then [ a_checked () ] else []);
        ]
    in
    input ~a ()
  in
  let container =
    let a = match style with None -> [] | Some x -> [ a_style x ] in
    div
      ~a:(a_class [ "candidate-with-checkbox"; "clickable" ] :: a)
      [
        input;
        label
          ~a:[ a_label_for id ]
          [
            span ~a:[ a_class [ appearance ] ] [];
            span ~a:[ a_class [ "candidate-info" ] ] [ label_ ];
          ];
      ]
  in
  ( {
      input = Tyxml_js.To_dom.of_input input;
      container = Tyxml_js.To_dom.of_div container;
    },
    container )

let is_narrow () = Dom_html.window##.innerWidth < 800

(* From green to yellow to red: hue, saturation, lightness *)
let grade_colors =
  [|
    (121., 78., 27.);
    (121., 59., 44.);
    (105., 55., 60.);
    (47., 91., 55.);
    (37., 100., 50.);
    (23., 100., 51.);
    (14., 100., 35.);
  |]

let grade_color ~number_of_grades i =
  if number_of_grades < 2 then None
  else
    let last = Array.length grade_colors - 1 in
    let x = float (i * last) /. float (number_of_grades - 1) in
    let low = min (int_of_float x) (last - 1) in
    let h, s, l = grade_colors.(low) and h', s', l' = grade_colors.(low + 1) in
    let mix a b = a +. ((b -. a) *. (x -. float low)) in
    Some
      (Printf.sprintf "hsl(%.2f, %.2f%%, %.2f%%)" (mix h h') (mix s s')
         (mix l l'))
