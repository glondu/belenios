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
open Belenios_js
open Belenios_js.Common

type contents = Html_types.div_content_fun elt list

type step =
  | Input_credential
  | Answer_questions
  | Review_and_encrypt
  | Authenticate
  | Confirm

let get_container () =
  match Dom_html.getElementById_opt "vote-app" with
  | None -> failwith "#vote-app is missing"
  | Some x -> x

let make_header ?(a = []) ~title ~description () =
  let open (val !I18n.gettext) in
  let server = s_ "Election server" in
  div
    ~a:(a_id "header" :: a_class [ "page-header" ] :: a)
    [
      div
        ~a:[ a_class [ "page-header__logo" ]; a_aria "hidden" [ "true" ] ]
        [
          img ~src:"LOGO" ~alt:server
            ~a:[ a_class [ "page-header__logo__image" ]; a_title server ]
            ();
        ];
      div
        ~a:[ a_class [ "page-header__titles" ] ]
        [
          h1
            ~a:
              [
                a_class [ "page-header__titles__election-name" ];
                a_id "election_name";
              ]
            [ Ui.markup title ];
          p
            ~a:
              [
                a_class [ "page-header__titles__election-description" ];
                a_id "election_description";
              ]
            [ Ui.markup description ];
        ];
      div ~a:[ a_class [ "page-header__right" ]; a_id "election_logo" ] [];
    ]

let make_progress current =
  let open (val !I18n.gettext) in
  let steps =
    [
      (Input_credential, s_ "Input credential");
      (Answer_questions, s_ "Answer to questions");
      (Review_and_encrypt, s_ "Review and encrypt");
      (Authenticate, s_ "Authentication");
      (Confirm, s_ "Confirmation");
    ]
  in
  let last = List.length steps - 1 in
  let make_step i (step, title) =
    let class_if b x = if b then [ x ] else [] in
    let is_current = step = current in
    div
      ~a:
        [
          a_class
            (List.concat
               [
                 [ "progress__step" ];
                 class_if is_current "progress__step--current";
                 class_if (not is_current) "progress__step--not-current";
                 (* steps are declared in order *)
                 class_if (step < current) "progress__step--done";
               ]);
        ]
      [
        div
          ~a:
            [
              a_class
                (List.concat
                   [
                     [ "progress__step__dot-container" ];
                     class_if (i > 0) "line-left";
                     class_if (i < last) "line-right";
                   ]);
            ]
          [ div ~a:[ a_class [ "progress__step__dot" ] ] [] ];
        span ~a:[ a_class [ "progress__step__title" ] ] [ txt title ];
        span
          ~a:[ a_class [ "progress__step__short-title" ]; a_title title ]
          [ txt @@ Printf.sprintf (f_ "Step %d") (i + 1) ];
      ]
  in
  div ~a:[ a_class [ "progress" ] ] (List.mapi make_step steps)

let make_footer contents = div ~a:[ a_class [ "page-footer" ] ] contents

let make_election_footer election =
  let open (val !I18n.gettext) in
  let module W = (val election : ELECTION) in
  make_footer
    [
      div
        ~a:[ a_class [ "page-footer__election-uuid-container" ] ]
        [
          txt @@ Printf.sprintf (f_ "Election UUID: %s") (Uuid.to_string W.uuid);
        ];
      div
        ~a:[ a_class [ "page-footer__election-footprint-container" ] ]
        [
          txt
          @@ Printf.sprintf
               (f_ "Election fingerprint: %s")
               (Hash.to_b64 W.fingerprint);
        ];
    ]

let show_generic ~title contents =
  replace_contents (get_container ())
    [
      div
        ~a:[ a_class [ "page" ] ]
        [
          make_header ~title ~description:"" ();
          div ~a:[ a_class [ "page-body" ] ] contents;
          make_footer [];
        ];
    ]

(* The header and the footer are kept from one step to the other *)
let current = ref None

let get_main election =
  match !current with
  | Some (x, main) when x == election -> main
  | _ ->
      let module W = (val election : ELECTION) in
      let main = div ~a:[ a_class [ "page-body" ]; a_id "main" ] [] in
      replace_contents (get_container ())
        [
          div
            ~a:[ a_class [ "page" ] ]
            [
              make_header ~title:W.template.name
                ~description:W.template.description
                ~a:(Ui.language_attributes W.template.language)
                ();
              main;
              make_election_footer election;
            ];
        ];
      set_logo W.uuid;
      let main = Tyxml_js.To_dom.of_div main in
      current := Some (election, main);
      main

let show_election election step contents =
  replace_contents (get_main election) (make_progress step :: contents);
  Compat.scroll 0 0
