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
open Tyxml_js.Html
open Belenios
open Belenios_js
open Belenios_js.Common
open Booth_model

(* Parameters given in the fragment of the URL *)

type parameters = {
  uuid : string option;
  credential : string option;
  state : string option; (* given by the server after the authentication *)
  preview : bool; (* the ballot is not submitted *)
}

(* Only the format of credentials is checked by the booth *)
let dummy_credential = "XXXXX-XXXXXX-XXXXX-XXXXXX"

let get_parameters () =
  let location = Dom_html.window##.location in
  let arguments =
    (* the hash includes the leading "#", if it is not empty *)
    Js.to_string (location##.hash##substring_toEnd 1) |> Url.decode_arguments
  in
  let get key = List.assoc_opt key arguments in
  let () =
    (* remove the credential from the URL (and the browser history) *)
    if List.mem_assoc "credential" arguments then
      let arguments = List.remove_assoc "credential" arguments in
      location##replace (Js.string ("#" ^ Url.encode_arguments arguments))
  in
  let preview = List.mem_assoc "draft" arguments in
  let credential =
    if preview then Some dummy_credential else get "credential"
  in
  { uuid = get "uuid"; credential; state = get "state"; preview }

(* Errors *)

let string_of_exn = function Failure x -> x | e -> Printexc.to_string e
let alert_exn e = alert ("Error: " ^ string_of_exn e)

let async f =
  let@ () = Lwt.async in
  let@ e = Lwt.catch f in
  alert_exn e;
  Lwt.return_unit

(* Booth for a given election *)

(* Incremented each time another page is shown, so that the result of a
   computation for a page which has been left is ignored *)
let page_id = ref 0

let start_page () =
  incr page_id;
  let id = !page_id in
  fun () -> id = !page_id

(* Must be called when [Ui.is_narrow] has changed *)
let update_layout = ref ignore

let show_confirmation election get_contents =
  let _ : unit -> bool = start_page () in
  update_layout := ignore;
  let container = div ~a:[ a_id "authentication-done" ] [] in
  Page.show_election election Confirm [ container ];
  let@ () = async in
  let* configuration = Cast.get_configuration () in
  let* contents = get_contents configuration in
  replace_contents (Tyxml_js.To_dom.of_div container) contents;
  Lwt.return_unit

(* Steps after the input of the credential *)
let start_voting ~preview election questions voter =
  let module W = (val election : ELECTION) in
  let language = W.template.language in
  let rec questions_page =
    lazy (Questions.make ~language questions ~on_submit:show_review)
  and show_questions () =
    let _ : unit -> bool = start_page () in
    let x = Lazy.force questions_page in
    update_layout := x.update_layout;
    (* the window may have been resized on another page *)
    x.update_layout ();
    Page.show_election election Answer_questions x.contents
  and show_review answers =
    let ballot = ref None in
    let rec page =
      lazy
        (Review.make ~language election questions answers
           ~on_previous:show_questions ~on_next)
    and show () =
      let x = Lazy.force page in
      update_layout := x.Review.update_layout;
      x.update_layout ();
      Page.show_election election Review_and_encrypt x.contents
    and on_next () =
      if preview then Dom_html.window##close
      else Option.iter (submit ~on_error:show) !ballot
    in
    let is_current_page = start_page () in
    show ();
    let@ () = async in
    Lwt.catch
      (fun () ->
        (* the encryption blocks the browser: let it show the page first *)
        let* () = Js_of_ocaml_lwt.Lwt_js.sleep 0.05 in
        if is_current_page () then (
          let x = Voting.encrypt_ballot voter answers in
          ballot := Some x;
          (Lazy.force page).show_ballot x);
        Lwt.return_unit)
      (fun e ->
        if is_current_page () then (
          alert_exn e;
          (* go back to the questions instead of waiting forever *)
          show_questions ());
        Lwt.return_unit)
  and submit ~on_error { Voting.ballot; _ } =
    let _ : unit -> bool = start_page () in
    update_layout := ignore;
    Page.show_election election Authenticate [];
    let@ () = async in
    let* x = Cast.post_ballot W.uuid ~ballot:(Json.of_string ballot) in
    let () =
      match x with
      | Ok state ->
          let target = make_login_target ~state in
          Dom_html.window##.location##.href := Js.string target
      | Error `UnexpectedResponse ->
          alert
            ("Error: "
            ^ Belenios_ui.Confirmation.explain_cast_error !I18n.gettext
                `UnexpectedResponse);
          (* go back to the review, so that the voter can try again *)
          on_error ()
      | Error error ->
          show_confirmation election (fun configuration ->
              Lwt.return
              @@ Cast.confirmation configuration election (Error error))
    in
    Lwt.return_unit
  in
  show_questions ()

let run_election ~preview ?credential election =
  let open (val !I18n.gettext) in
  let module W = (val election : ELECTION) in
  (* fails now if there is an unsupported question *)
  let questions = Array.map Answer.parse_question W.template.questions in
  let rec show_credential () =
    let _ : unit -> bool = start_page () in
    update_layout := ignore;
    let input =
      Tyxml_js.Html.input
        ~a:
          [
            a_input_type `Text; a_class [ "nice-text-input" ]; a_id "credential";
          ]
        ()
    in
    let dom = Tyxml_js.To_dom.of_input input in
    let submit () =
      match String.trim (Js.to_string dom##.value) with
      | "" -> ()
      | x -> check_credential x
    in
    dom##.onkeyup :=
      Dom_html.handler (fun e ->
          if e##.keyCode = 13 then submit ();
          Js._true);
    let block = "input-credential-section" in
    Page.show_election election Input_credential
      [
        div
          ~a:[ a_class [ block ^ "__container" ] ]
          [
            div
              ~a:[ a_class [ block ] ]
              [
                div
                  ~a:[ a_class [ block ^ "__instruction-container" ] ]
                  [
                    div
                      ~a:[ a_class [ block ^ "__instruction" ] ]
                      [ p [ txt @@ s_ "Please enter your credential:" ]; input ];
                    Ui.nice_button `Blue (s_ "Next") submit
                      ~classes:[ block ^ "__button" ];
                  ];
              ];
          ];
      ]
  and check_credential credential =
    let@ () = async in
    let* x = Voting.check_credential election credential in
    let () =
      match x with
      | Ok voter -> start_voting ~preview election questions voter
      | Error `Invalid ->
          alert @@ s_ "Invalid credential!";
          show_credential ()
    in
    Lwt.return_unit
  in
  match credential with
  | None -> show_credential ()
  | Some x -> check_credential x

(* Loading of the election *)

let show_message ~title message =
  Page.show_generic ~title
    [
      div ~a:[ a_style "text-align: center; padding: 30px 0;" ] [ txt message ];
    ]

let load_election { credential; state; preview; _ } uuid =
  show_message ~title:"Loading..." "Loading...";
  let on_error x = show_message ~title:"Error" ("Error: " ^ x) in
  let@ () = async in
  Lwt.catch
    (fun () ->
      let uuid = Uuid.of_string uuid in
      let url = Printf.sprintf "elections/%s/election" (Uuid.to_string uuid) in
      let* x = with_busy (fun () -> Http.get !/url) in
      let () =
        match x.code with
        | 200 -> (
            let election = !*Election.t_d x.content in
            match state with
            | None -> run_election ~preview ?credential election
            | Some state ->
                show_confirmation election (fun configuration ->
                    Cast.get_confirmation configuration election ~state))
        | _ ->
            on_error
              "Could not load this election. Maybe no election exists with \
               this identifier."
      in
      Lwt.return_unit)
    (fun e ->
      on_error
        (Printf.sprintf "Could not load this election (%s)." (string_of_exn e));
      Lwt.return_unit)

let choose_election parameters =
  let open (val !I18n.gettext) in
  let uuid, get_uuid = input `Text ~a:[ a_id "uuid" ] in
  let election, get_election = textarea "" ~a:[ a_id "election_params" ] in
  let load_from_parameters () =
    match !*Election.t_d (get_election ()) with
    | exception e ->
        alert
        @@ Printf.sprintf
             "Election parameters seem to be invalid. Parsing error: %s"
             (string_of_exn e)
    | election -> (
        try run_election ~preview:parameters.preview election
        with e -> (* unsupported question *) alert_exn e)
  in
  Page.show_generic ~title:(s_ "Belenios booth")
    [
      div
        ~a:[ a_style "padding: 30px;" ]
        [
          h2 [ txt @@ s_ "Load an election on this server by giving its UUID:" ];
          uuid;
          br ();
          Ui.nice_button `White (s_ "Load from UUID") (fun () ->
              load_election parameters (get_uuid ()));
          h2 [ txt @@ s_ "Load any election by giving its parameters:" ];
          election;
          br ();
          Ui.nice_button `White (s_ "Load from parameters") load_from_parameters;
        ];
    ]

let () =
  let parameters = get_parameters () in
  let was_narrow = ref (Ui.is_narrow ()) in
  Dom_html.window##.onresize :=
    Dom_html.handler (fun _ ->
        let is_narrow = Ui.is_narrow () in
        if is_narrow <> !was_narrow then (
          was_narrow := is_narrow;
          !update_layout ());
        Js._true);
  let@ () = async in
  let lang = Language.get (get_language ()) in
  let* () = I18n.init ~dir:!!"static/" ~component:"voter" ~lang in
  let open (val !I18n.gettext) in
  document##.title := Js.string (s_ "Belenios booth");
  let () =
    match parameters.uuid with
    | None -> choose_election parameters
    | Some uuid -> load_election parameters uuid
  in
  Lwt.return_unit
