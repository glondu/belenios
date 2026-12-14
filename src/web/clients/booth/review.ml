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

type t = {
  contents : Html_types.div_content_fun elt list;
  update_layout : unit -> unit;
  show_ballot : Voting.encrypted_ballot -> unit;
}

let make_spinner () =
  div
    ~a:[ a_class [ "lds-spinner" ]; a_style "margin-top: 15px;" ]
    (List.init 12 (fun _ -> div []))

let select_contents e =
  let range = document##createRange in
  range##selectNodeContents (e :> Dom.node Js.t);
  let selection = Dom_html.window##getSelection in
  selection##removeAllRanges;
  selection##addRange range

let make_tracker election tracker =
  let open (val !I18n.gettext) in
  let onclick e =
    Js.Opt.iter e##.currentTarget select_contents;
    true
  in
  let file = Voting.format_tracker election tracker in
  div
    [
      p [ txt @@ s_ "Your ballot has been encrypted, but not cast yet!" ];
      div
        [
          span [ txt @@ s_ "Your smart ballot tracker is:" ];
          div
            ~a:
              [
                a_class
                  [ "review-encrypt-section__smart-ballot-tracker-container" ];
              ]
            [
              span
                ~a:
                  [
                    a_class [ "review-encrypt-section__smart-ballot-tracker" ];
                    a_id "smart_ballot_tracker";
                    a_onclick onclick;
                  ]
                [ txt tracker ];
            ];
          div
            [
              span
                [
                  txt
                  @@ s_
                       "Please save it to check later that your vote has been \
                        taken into account.";
                ];
              a ~href:file.contents
                ~a:
                  [
                    a_class [ "nice-button"; "nice-button--white" ];
                    a_download (Some file.filename);
                    a_style "margin-left: 5px;";
                  ]
                (s_ "Download");
            ];
        ];
    ]

let make ~language election questions answers ~on_previous ~on_next =
  let open (val !I18n.gettext) in
  let button_style = "padding: 10px 13px; min-width: 38px;" in
  let ballot =
    textarea ""
      ~a:[ a_id "ballot"; a_name "encrypted_vote"; a_readonly () ]
      ~rows:1
  in
  let make_recap () = [ Recap.make ~language questions answers ] in
  let recap = div (make_recap ()) in
  let encryption =
    div
      ~a:[ a_class [ "review-encrypt-section__encryption-section" ] ]
      [
        div
          [
            div
              [ txt @@ s_ "Please wait while your ballot is being encrypted…" ];
            make_spinner ();
          ];
      ]
  in
  let buttons =
    div
      ~a:[ a_style "margin-top: 20px; text-align: center;" ]
      [
        Ui.nice_button `Default (s_ "Previous") on_previous
          ~style:(button_style ^ " margin-right: 20px;");
      ]
  in
  let contents =
    div
      ~a:[ a_id "ballot_div" ]
      [
        div
          ~a:[ a_id "ballot_form" ]
          [
            div
              ~a:[ a_style "display: none;" ]
              [ txt @@ s_ "Encrypted ballot:"; fst ballot ];
            div
              ~a:[ a_class [ "review-encrypt-section" ] ]
              [
                h2
                  [
                    txt
                    @@ s_
                         "Your ballot is not yet in the ballot box, and has \
                          the following content:";
                  ];
                recap;
                encryption;
                buttons;
              ];
          ];
      ]
  in
  let show_ballot (x : Voting.encrypted_ballot) =
    (Tyxml_js.To_dom.of_textarea (fst ballot))##.value := Js.string x.ballot;
    replace_contents
      (Tyxml_js.To_dom.of_div encryption)
      [ make_tracker election x.tracker ];
    appendElements
      (Tyxml_js.To_dom.of_div buttons)
      [
        Ui.nice_button `Blue (s_ "Next") on_next
          ~style:(button_style ^ " margin-left: 20px;");
      ]
  in
  {
    contents = [ contents ];
    update_layout =
      (fun () ->
        replace_contents (Tyxml_js.To_dom.of_div recap) (make_recap ()));
    show_ballot;
  }
