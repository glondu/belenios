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
open Belenios_js
open Belenios_js.Common
open Booth_model

type t = {
  contents : Html_types.div_content_fun elt list;
  update_layout : unit -> unit;
}

let get_description question =
  let open (val !I18n.gettext) in
  match question with
  | Answer.Select { min; max; _ } when min = max ->
      Printf.sprintf (f_ "Number of answers to select: %d.") min
  | Select { min; max; _ } ->
      Printf.sprintf
        (f_ "Number of answers to select: between %d and %d.")
        min max
  | Lists _ ->
      s_
        "Please select a list of candidates and unselect any candidates you do \
         not wish to include."
  | Majority_judgment _ ->
      s_ "Please grade each candidate before moving on to next step."
  | Schulze _ | Stv _ ->
      s_
        "Please rank candidates by preference. Unranked candidates, if any, \
         are considered (equally) less preferred."
  | Numbers _ -> ""

let string_of_problem problem =
  let open (val !I18n.gettext) in
  match problem with
  | Answer.Blank_and_other ->
      s_ "You cannot check blank vote and another answer."
  | Too_few { min } ->
      Printf.sprintf (f_ "Too few answers are selected. Minimum: %d.") min
  | Too_many { max } ->
      Printf.sprintf (f_ "Too many answers are selected. Maximum: %d.") max
  | Missing_grade { candidate } ->
      Printf.sprintf
        (f_ "Please select a grade for candidate %d.")
        (candidate + 1)
  | Invalid_number -> s_ "Please enter non-negative integers."

type question = {
  container : Dom_html.divElement Js.t;
  alerts : Dom_html.divElement Js.t;
  answers : Answers.t;
}

let block = "question-with-votable-answers"

let make_question ~language index question =
  let alerts = div ~a:[ a_class [ block ^ "__alerts" ] ] [] in
  let alerts_dom = Tyxml_js.To_dom.of_div alerts in
  let rec answers =
    lazy
      (Answers.make ~language ~index question ~on_change:(fun () ->
           clear_content alerts_dom;
           (Lazy.force answers).Answers.set_alerts []))
  in
  let answers = Lazy.force answers in
  let contents =
    div
      ~a:[ a_class [ block; block ^ "--hidden" ] ]
      [
        h3
          ~a:
            (a_class [ block ^ "__question-title" ]
            :: Ui.language_attributes language)
          [ Ui.markup (Answer.get_title question) ];
        p
          ~a:[ a_class [ block ^ "__question-description" ] ]
          [ txt @@ get_description question ];
        answers.contents;
        alerts;
      ]
  in
  ( { container = Tyxml_js.To_dom.of_div contents; alerts = alerts_dom; answers },
    contents )

let show_issues q issues =
  replace_contents q.alerts
    (List.map (fun x -> p [ txt @@ string_of_problem x.Answer.problem ]) issues);
  q.answers.set_alerts (List.concat_map (fun x -> x.Answer.candidates) issues)

let make_navigation ~on_previous ~on_next =
  let open (val !I18n.gettext) in
  let button_style = "padding: 10px 13px;" in
  let info = div ~a:[ a_class [ "vote-navigation__info" ] ] [] in
  let previous =
    Ui.nice_button `Default ~style:button_style
      ~classes:[ "vote-navigation__previous-button" ]
      (s_ "Previous") on_previous
  in
  let next =
    Ui.nice_button `Blue ~style:button_style
      ~classes:[ "vote-navigation__next-button" ]
      (s_ "Next") on_next
  in
  let contents =
    div
      ~a:[ a_class [ "vote-navigation-container" ] ]
      [
        div
          ~a:[ a_class [ "vote-navigation" ] ]
          [
            info;
            div
              ~a:[ a_class [ "vote-navigation__previous-button-container" ] ]
              [ previous ];
            div
              ~a:[ a_class [ "vote-navigation__next-button-container" ] ]
              [ next ];
          ];
      ]
  in
  (contents, Tyxml_js.To_dom.of_div info, Tyxml_js.To_dom.of_button previous)

let make ~language questions ~on_submit =
  let open (val !I18n.gettext) in
  let n = Array.length questions in
  let questions, contents =
    Array.split (Array.mapi (make_question ~language) questions)
  in
  let current = ref 0 in
  let rec navigation =
    lazy
      (make_navigation
         ~on_previous:(fun () -> if !current > 0 then go_to (!current - 1))
         ~on_next)
  and go_to i =
    let _, info, previous = Lazy.force navigation in
    current := i;
    Array.iteri
      (fun j q -> Ui.set_class q.container (block ^ "--hidden") (j <> i))
      questions;
    info##.textContent :=
      Js.some @@ Js.string (Printf.sprintf (f_ "Question %d of %d") (i + 1) n);
    previous##.style##.display := Js.string (if i = 0 then "none" else "");
    Compat.scroll 0 0
  and on_next () =
    let q = questions.(!current) in
    match q.answers.get () with
    | Error issues -> show_issues q issues
    | Ok _ when !current + 1 < n -> go_to (!current + 1)
    | Ok _ ->
        (* the previous answers have been checked when leaving them *)
        let get q =
          match q.answers.Answers.get () with
          | Ok x -> x
          | Error _ -> failwith "invalid answer"
        in
        on_submit (Array.map get questions)
  in
  let navigation_contents, _, _ = Lazy.force navigation in
  go_to 0;
  {
    contents = Array.to_list contents @ [ navigation_contents ];
    update_layout =
      (fun () -> Array.iter (fun q -> q.answers.update_layout ()) questions);
  }
