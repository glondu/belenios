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

open Js_of_ocaml_tyxml.Tyxml_js.Html
open Belenios
open Booth_model

let mapi_to_list f xs = Array.to_list (Array.mapi f xs)

let make_question ~class_ question contents =
  div
    ~a:[ a_class [ class_ ] ]
    [
      h3
        ~a:[ a_class [ "whole-vote-recap__question-title" ] ]
        [ Ui.markup (Answer.get_title question) ];
      contents;
    ]

let make_select question (q : Question.Homomorphic.question) answer =
  let open (val !Belenios_js.I18n.gettext) in
  let blank = if q.blank then [| txt @@ s_ "Blank vote" |] else [||] in
  let labels = Array.append blank (Array.map Ui.markup q.answers) in
  let selected =
    Shape.to_array answer
    |> mapi_to_list (fun i x -> if x = 0 then [] else [ li [ labels.(i) ] ])
    |> List.concat
  in
  ul ~a:[ a_class [ "classic-vote-recap__answers-to-question" ] ] selected
  |> make_question ~class_:"classic-vote-recap" question

let make_lists question (q : Question.Lists.question) answer =
  let make_list i answer =
    let answer = Shape.to_array answer in
    if answer.(0) = 0 then []
    else
      let make_candidate j x =
        let class_ = "lists-vote-recap__candidate" in
        div
          ~a:
            [
              a_class
                (class_ :: (if x = 0 then [ class_ ^ "-strikethrough" ] else []));
            ]
          [ Ui.markup q.answers.(i).(j + 1) ]
      in
      let candidates = Array.sub answer 1 (Array.length answer - 1) in
      [
        li
          (Ui.markup q.answers.(i).(0) :: mapi_to_list make_candidate candidates);
      ]
  in
  let selected =
    Shape.to_shape_array answer |> mapi_to_list make_list |> List.concat
  in
  ul ~a:[ a_class [ "lists-vote-recap__answers-to-question" ] ] selected
  |> make_question ~class_:"classic-vote-recap" question

let make_majority_judgment question (q : Question.Non_homomorphic.question)
    ({ blank; grades } : Question.Non_homomorphic.mj_extra) answer =
  let open (val !Belenios_js.I18n.gettext) in
  let make_candidate i grade =
    let grade = grade - 1 in
    let block, variable =
      if Ui.is_narrow () then
        ( "majority-judgment-vote-recap-for-candidate-small",
          "--selected-grade-color" )
      else
        ( "majority-judgment-vote-recap-for-candidate-big",
          "--majority-judgment-selected-grade-color" )
    in
    let style =
      match Ui.grade_color ~number_of_grades:(Array.length grades) grade with
      | None -> []
      | Some color -> [ a_style (Printf.sprintf "%s: %s;" variable color) ]
    in
    div
      ~a:(a_class [ block ] :: style)
      [
        div
          ~a:[ a_class [ block ^ "__candidate-name" ] ]
          [ Ui.markup q.answers.(i) ];
        div ~a:[ a_class [ block ^ "__selected-grade" ] ] [ txt grades.(grade) ];
      ]
  in
  let contents =
    if blank && Answer.is_blank answer then [ div [ txt @@ s_ "Blank vote" ] ]
    else mapi_to_list make_candidate (Shape.to_array answer)
  in
  div
    ~a:[ a_class [ "majority-judgment-vote-recap__answers-to-question" ] ]
    contents
  |> make_question ~class_:"majority-judgment-vote-recap" question

(* [make_ranked] takes the candidates of each rank, and returns levels made of
   a title and candidates *)
let make_preferential question (q : Question.Non_homomorphic.question) ~blank
    make_ranked answer =
  let open (val !Belenios_js.I18n.gettext) in
  let make_level (title, candidates) =
    let block = "preferential-voting-vote-recap__preference-level" in
    let make_candidate x =
      div ~a:[ a_class [ "preferential-voting-vote-recap__candidate" ] ] x
    in
    div
      ~a:[ a_class [ block ] ]
      [
        div ~a:[ a_class [ block ^ "__title" ] ] [ txt title ];
        div
          ~a:[ a_class [ block ^ "__candidates" ] ]
          (List.map make_candidate candidates);
      ]
  in
  let contents =
    if blank && Answer.is_blank answer then
      [ div ~a:[ a_style "padding-left: 40px;" ] [ txt @@ s_ "Blank vote" ] ]
    else
      let { Ranking.levels; not_ranked } =
        Ranking.of_ranks (Shape.to_array answer)
      in
      let get_name i = Ui.markup q.answers.(i) in
      let not_ranked_level =
        match not_ranked with
        | [] -> []
        | xs -> [ (s_ "Not ranked", List.map (fun i -> [ get_name i ]) xs) ]
      in
      List.map make_level
        (make_ranked ~get_name ~all:(not_ranked = []) levels @ not_ranked_level)
  in
  div
    ~a:[ a_class [ "preferential-voting-vote-recap__answers-to-question" ] ]
    contents
  |> make_question ~class_:"preferential-voting-vote-recap" question

let make_schulze_levels ~get_name ~all:_ ranked =
  let open (val !Belenios_js.I18n.gettext) in
  List.mapi
    (fun i xs ->
      ( Printf.sprintf (f_ "Preference %d") (i + 1),
        List.map (fun i -> [ get_name i ]) xs ))
    ranked

let make_stv_levels ~get_name ~all ranked =
  let open (val !Belenios_js.I18n.gettext) in
  let make_candidate rank i =
    [ txt (Printf.sprintf "%d. " (rank + 1)); get_name i ]
  in
  match List.concat ranked with
  | [] -> []
  | xs -> [ ((if all then "" else s_ "Ranked"), List.mapi make_candidate xs) ]

let make_numbers question (q : Question.Non_homomorphic.question) answer =
  let make_candidate i x =
    li [ Ui.markup q.answers.(i); txt (Printf.sprintf ": %d" x) ]
  in
  ul
    ~a:[ a_class [ "classic-vote-recap__answers-to-question" ] ]
    (mapi_to_list make_candidate (Shape.to_array answer))
  |> make_question ~class_:"classic-vote-recap" question

let make_answer question answer =
  match question with
  | Answer.Select q -> make_select question q answer
  | Lists q -> make_lists question q answer
  | Majority_judgment (q, x) -> make_majority_judgment question q x answer
  | Schulze (q, { blank }) ->
      make_preferential question q ~blank make_schulze_levels answer
  | Stv (q, { blank; _ }) ->
      make_preferential question q ~blank make_stv_levels answer
  | Numbers q -> make_numbers question q answer

let make ~language questions answers =
  div
    ~a:(a_class [ "whole-vote-recap" ] :: Ui.language_attributes language)
    (Array.to_list (Array.map2 make_answer questions answers))
