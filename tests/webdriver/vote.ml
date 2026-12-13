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

  let candidate_selector i j = Printf.sprintf "#question_%d__candidate_%d" i j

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
    (* ArrowDown *)
    let* () = session#send_keys e "\u{E015}" in
    let* () = Lwt_unix.sleep 0.5 in
    let* () = session#send_keys e " " in
    Lwt_unix.sleep 1.

  let visible_question =
    ".question-with-votable-answers:not(.question-with-votable-answers--hidden)"

  (* Click on "Next" when the current answer is invalid: the booth must
     show an alert. If it wrongly accepts the answer, the question
     disappears, and so does the alert. *)
  let check_next_refused (session : Webdriver.helpers) =
    let* () = session#click_on ~selector:".vote-navigation__next-button" in
    let@ _ =
      session#with_single_element
        ~selector:
          (visible_question ^ " .question-with-votable-answers__alerts p")
        ()
    in
    Lwt.return_unit

  let answer_question (session : Webdriver.helpers) i = function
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
                  (visible_question
                 ^ " \
                    .preferential-voting__column-actions__action__delete-preference-level"
                  )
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
    | Admin.Majority_judgment { answers; _ } ->
        (* Give the worst, best and middle grades to the three answers
           (Admin.check_text_results relies on it). The booth has two
           layouts, depending on the width of the window: use both, and
           check that grades are kept when switching. *)
        if List.length answers <> 3 then
          Lwt.fail @@ Failure "majority judgment questions need 3 answers"
        else
          let grade_big j g =
            session#click_on
              ~selector:
                (Printf.sprintf "label[for=question_%d__candidate_%d_grade_%d]"
                   i j g)
          in
          let grade_small j g =
            session#click_on
              ~selector:
                (Printf.sprintf
                   "%s .majority-judgment-vote-small-candidate:nth-child(%d) \
                    option[value=\"%d\"]"
                   visible_question (j + 1) g)
          in
          let* () = session#set_window_rect ~width:1000 ~height:800 () in
          let* () = grade_big 0 2 in
          (* change the grade of the second answer *)
          let* () = grade_big 1 2 in
          let* () = grade_big 1 0 in
          (* the third answer has no grade *)
          let* () = check_next_refused session in
          let* () = session#set_window_rect ~width:600 ~height:800 () in
          let* () = grade_small 2 1 in
          session#click_on ~selector:".vote-navigation__next-button"
    | Admin.Lists { lists; _ } -> (
        (* Select the second list, without its last candidate
           (Admin.check_text_results relies on it). On the way, try to
           select nothing, and select the first list, which must be
           unselected when the second one is selected. *)
        match lists with
        | _ :: (_, (_ :: _ :: _ as candidates)) :: _ ->
            let select_list l =
              session#click_on
                ~selector:
                  (Printf.sprintf
                     "%s .candidate-list:nth-child(%d) \
                      .candidate-list__list-name"
                     visible_question (l + 1))
            in
            let* () = check_next_refused session in
            let* () = select_list 0 in
            let* () = select_list 1 in
            (* all candidates are initially selected *)
            let* () =
              session#click_on
                ~selector:
                  (Printf.sprintf
                     "label[for=question_%d__choice_1_candidate_%d]" i
                     (List.length candidates - 1))
            in
            session#click_on ~selector:".vote-navigation__next-button"
        | _ ->
            Lwt.fail
            @@ Failure
                 "Lists questions need at least 2 lists, and 2 candidates in \
                  the second one")

  let check_logo (session : Webdriver.helpers) =
    match config.logo with
    | None -> Lwt.return_unit
    | Some _ -> session#wait_for_image ~selector:"#election_logo img"

  let submit_ballot (session : Webdriver.helpers) ~credential =
    let url = Printf.sprintf "%s/election#%s" belenios election_id in
    let* () = session#navigate_to url in
    let* () = check_logo session in
    let* () = session#click_on ~selector:"#start" in
    let* () = session#fill_with ~selector:"#credential" credential in
    (* now in the booth, which is another page *)
    let* () = check_logo session in
    let* () = session#click_on ~selector:".input-credential-section__button" in
    let* () =
      Lwt_list.iteri_s (fun i q -> answer_question session i q) config.questions
    in
    session#click_on_last_button

  let vote ~voter ~credential ~auth =
    Printf.printf "  Voter %s votes...\n%!" voter;
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let* () = submit_ballot session ~credential in
    let* () = auth session in
    let@ _ = session#with_single_element ~selector:".final_step_ok" () in
    Lwt.return_unit

  (* The booth only checks the format of credentials, so a credential with
     a typo is rejected by the server when the ballot is submitted. The
     booth must show it. *)
  let vote_with_typo ~credential =
    Printf.printf "  Voting with a typo in the credential...\n%!";
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let credential =
      let n = String.length credential - 1 in
      String.sub credential 0 n ^ if credential.[n] = '2' then "3" else "2"
    in
    let* () = submit_ballot session ~credential in
    let@ _ = session#with_single_element ~selector:".final_step_fail" () in
    (* 400 means that the server gives a reason, which is then shown *)
    let* x =
      session#execute
        ~script:
          {|return performance.getEntriesByType("resource").filter(x => x.name.endsWith("/ballots")).map(x => x.responseStatus);|}
        ~args:[]
    in
    match x with
    | Some (`List [ `Int 400 ]) -> Lwt.return_unit
    | _ ->
        Printf.ksprintf failwith "unexpected status of rejected ballot: %s"
          (match x with None -> "nothing" | Some x -> Yojson.Safe.to_string x)
end
