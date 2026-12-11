(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2024-2024 Inria                                           *)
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
open Common

module type CONFIG = sig
  val headless : bool
  val webdriver : string
  val belenios : string
  val config : Admin.config
  val election_id : string
  val emails : in_channel
end

type authenticator = Webdriver.helpers -> unit Lwt.t

module Make (Config : CONFIG) = struct
  open Config

  let auth_email ~username session =
    let* () = Lwt_unix.sleep 1. in
    let x = Emails.parse emails in
    match Emails.extract_code x username with
    | Some code ->
        let* () = session#fill_with ~selector:"input[type=text]" code in
        session#click_on ~selector:"input[type=submit]"
    | None ->
        Lwt.fail
        @@ Failure (Printf.sprintf "could not find code for %s" username)

  let candidate_selector i j =
    Printf.sprintf "[data-rfd-draggable-id=\"question_%d__candidate_%d\"]" i j

  (* Move candidate j of question i using its "Move to" dropdown *)
  let move_candidate session i j value =
    session#click_on
      ~selector:
        (Printf.sprintf "%s option[value=\"%s\"]" (candidate_selector i j) value)

  (* Move candidate j of question i one position down by keyboard
     drag-and-drop *)
  let drag_candidate_down (session : Webdriver.helpers) i j =
    let@ e =
      session#with_single_element ~selector:(candidate_selector i j) ()
    in
    let* () = session#send_keys e " " in
    let* () = Lwt_unix.sleep 0.5 in
    let* () =
      session#send_keys e "\xee\x80\x95"
      (* ArrowDown *)
    in
    let* () = Lwt_unix.sleep 0.5 in
    let* () = session#send_keys e " " in
    Lwt_unix.sleep 1.

  let answer_question session i = function
    | Admin.Select { min; blank; answers; _ } ->
        let* () =
          if min = 0 then Lwt.return_unit
          else if blank then
            session#click_on
              ~selector:
                (Printf.sprintf "label[for=question_%d__choice_%d]" i
                   (List.length answers))
          else Lwt.fail @@ Failure "do not know how to answer question"
        in
        session#click_on ~selector:".vote-navigation__next-button"
    | Admin.Schulze { answers; _ } ->
        (* Rank the first answer first, and leave the others not ranked
           (Admin.check_schulze_results relies on it). On the way, move
           the second answer to the first preference level and back, and
           try to delete the first (non-empty) preference level, which
           must be refused with an alert. *)
        if List.length answers < 3 then
          Lwt.fail @@ Failure "Schulze questions need at least 3 answers"
        else
          let move = move_candidate session i in
          let* () = move 0 "column-0" in
          let* () = move 1 "column-0" in
          let* () = move 1 "not-ranked" in
          let* () =
            let* xs =
              session#get_elements
                ~selector:
                  ".question-with-votable-answers:not(.question-with-votable-answers--hidden) \
                   .preferential-voting__column-actions__action__delete-preference-level"
            in
            match xs with
            | [] -> Lwt.fail @@ Failure "could not find delete button"
            | x :: _ ->
                let* () = session#click x in
                session#accept
          in
          session#click_on ~selector:".vote-navigation__next-button"
    | Admin.Stv { answers; _ } ->
        (* Rank the third answer first (Admin.check_stv_results relies on
           it), using all the ways to move ranked candidates. *)
        if List.length answers < 3 then
          Lwt.fail @@ Failure "STV questions need at least 3 answers"
        else
          let move = move_candidate session i in
          (* ranked: 0 1 2 *)
          let* () = move 0 "ranked" in
          let* () = move 1 "ranked" in
          let* () = move 2 "ranked" in
          (* move above a candidate placed before: 2 0 1 *)
          let* () = move 2 "ranked~0" in
          (* move above a candidate placed after: 0 2 1 *)
          let* () = move 2 "ranked~2" in
          (* drag one position down: 2 0 1 *)
          let* () = drag_candidate_down session i 0 in
          session#click_on ~selector:".vote-navigation__next-button"

  let vote ~voter ~credential ~auth =
    Printf.printf "  Voter %s votes...\n%!" voter;
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let url = Printf.sprintf "%s/election#%s" belenios election_id in
    let* () = session#navigate_to url in
    let* () = session#click_on ~selector:"#start" in
    let* () = session#fill_with ~selector:"#credential" credential in
    let* () = session#click_on ~selector:".input-credential-section__button" in
    let* () =
      Lwt_list.iteri_s (fun i q -> answer_question session i q) config.questions
    in
    let* () = session#click_on_last_button in
    let* () = auth session in
    let@ _ = session#with_single_element ~selector:".final_step_ok" () in
    Lwt.return_unit
end
