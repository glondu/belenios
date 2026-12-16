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

type admin =
  | Local of { username : string; password : string }
  | Demo of { username : string }

type question =
  | Select of {
      question : string;
      min : int;
      max : int;
      blank : bool;
      answers : string list;
    }
  | Schulze of { question : string; blank : bool; answers : string list }
  | Stv of { question : string; blank : bool; answers : string list }
  | Majority_judgment of {
      question : string;
      blank : bool;
      answers : string list;
    }
  | Lists of { question : string; lists : (string * string list) list }

type trustee = { name : string; email : string }
type trustee_mode = Basic | Threshold of int
type trustees = { mode : trustee_mode; trustees : trustee list }
type auth = Email
type external_registrar = { server : string; operator : string }
type registrar = { name : string; ext : external_registrar option }

type config = {
  logo : string option;
  questions : question list;
  voters : string list;
  trustees : trustees;
  registrar : registrar option;
  auth : auth;
}

module type CONFIG = sig
  val width : int
  val height : int
  val webdriver : string
  val belenios : string
  val headless : bool
  val admin : admin
  val config : config
  val emails : in_channel
end

type private_creds =
  | Creds of Yojson.Safe.t
  | Credop of { server : string; uuid : string; key : string }

type election_params = {
  id : string;
  private_keys : (string * string) list;
  private_creds : private_creds option;
}

module Make (Config : CONFIG) = struct
  open Config

  let accept_tos_if_needed session =
    let* elements = session#get_elements ~selector:"#accept_tos" in
    match elements with
    | [ e ] ->
        Printf.printf "    Accepting terms of service...\n%!";
        let* () = session#click e in
        session#implicit_wait
    | _ -> Lwt.return_unit

  let close_cookie_disclaimer_if_needed session =
    let* elements = session#get_elements ~selector:"#cookie-disclaimer-close" in
    match elements with
    | [ e ] ->
        Printf.printf "    Closing cookie disclaimer...\n%!";
        let* () = session#click e in
        session#implicit_wait
    | _ -> Lwt.return_unit

  let local_login session ~username ~password =
    Printf.printf "  Logging in %s as local:%s...\n%!" belenios username;
    let* () = session#click_on ~selector:"#login_local" in
    let* () = session#fill_with ~selector:"#username" username in
    let* () = session#fill_with ~selector:"#password" password in
    let* () = session#click_on ~selector:"input[type=submit]" in
    let* () = accept_tos_if_needed session in
    Lwt.return_unit

  let demo_login session ~username =
    Printf.printf "  Logging in %s as demo:%s...\n%!" belenios username;
    let do_login () =
      let* () = session#click_on ~selector:"#login_demo" in
      let* () = session#fill_with ~selector:"#username" username in
      let* () = session#click_on ~selector:"input[type=submit]" in
      accept_tos_if_needed session
    in
    let* () = do_login () in
    let* elements = session#get_elements ~selector:"input[type=text]" in
    match elements with
    | [ e ] ->
        Printf.printf "    Setting email address after first login...\n%!";
        let address = "admin@example.org" in
        let* () = session#clear e in
        let* () = session#send_keys e address in
        let* () = session#click_on ~selector:"input[type=submit]" in
        let* () = Lwt_unix.sleep 1. in
        let emails = Emails.parse emails in
        let code =
          match Emails.extract_code emails address with
          | None ->
              failwith @@ Printf.sprintf "could not find code for %s" address
          | Some x -> x
        in
        let* () = session#fill_with ~selector:"input[type=text]" code in
        let* () = session#click_on ~selector:"input[type=submit]" in
        do_login ()
    | _ -> Lwt.return_unit

  let login session =
    match admin with
    | Local { username; password } -> local_login session ~username ~password
    | Demo { username } -> demo_login session ~username

  let create_new_election session =
    Printf.printf "  Creating new election...\n%!";
    let* () = session#click_on ~selector:"#create_new_election" in
    let* x = session#get_url in
    let n = String.length x in
    let i = String.index x '#' + 1 in
    Lwt.return @@ String.sub x i (n - i)

  let set_name_and_description session ~name ~description =
    Printf.printf "    Setting election name and description...\n%!";
    let* () = session#click_on ~selector:"#tab_title" in
    let* () = session#fill_with ~selector:"#election_name_textarea" name in
    session#fill_with ~selector:"#election_description_textarea" description

  let set_logo (session : Webdriver.helpers) logo =
    Printf.printf "    Setting logo...\n%!";
    let* () = session#click_on ~selector:"#tab_title" in
    let* () =
      let@ e = session#with_single_element ~selector:"input[type=file]" () in
      let* () = session#send_file e (Filename.concat (Sys.getcwd ()) logo) in
      session#implicit_wait
    in
    session#wait_for_image ~selector:"img[alt='election logo']"

  let force_fill_with (session : Webdriver.helpers) ~selector text =
    let* () =
      let@ e = session#with_single_element ~selector () in
      let* () = session#clear e in
      session#implicit_wait
    in
    let* () =
      let@ e = session#with_single_element ~selector () in
      let* () = session#send_keys e text in
      session#implicit_wait
    in
    Lwt.return_unit

  let fill_with_num (session : Webdriver.helpers) ~selector x =
    let@ e = session#with_single_element ~selector () in
    (* Backspace, then the number *)
    let* () = session#send_keys e (Printf.sprintf "\u{E003}%d" x) in
    session#implicit_wait

  let set_question_and_answers session i ~kind question answers =
    let* () = session#click_on ~selector:(Printf.sprintf "#type%d_%d" i kind) in
    let* () =
      force_fill_with session ~selector:(Printf.sprintf "#q%d" i) question
    in
    let* () =
      Lwt_list.iter_s
        (fun _ ->
          let@ e =
            session#with_single_element ~selector:(Printf.sprintf "#qq%d" i) ()
          in
          let* () = session#click e in
          let* elements = session#get_sub_elements e ~selector:".add_answer" in
          match elements with
          | [] -> Lwt.fail @@ Failure "could not find .add_answer"
          | e :: _ ->
              let* () = session#click e in
              session#implicit_wait)
        answers
    in
    let* () =
      Lwt_list.iteri_s
        (fun j a ->
          force_fill_with session ~selector:(Printf.sprintf "#ans%d_%d" i j) a)
        answers
    in
    session#click_on ~selector:(Printf.sprintf "#qq%d" i)

  let click_first (session : Webdriver.helpers) ~selector =
    let* elements = session#wait_for_elements ~selector in
    match elements with
    | [] -> Printf.ksprintf failwith "could not find %s" selector
    | e :: _ ->
        let* () = session#click e in
        session#implicit_wait

  let set_question_and_lists session i question lists =
    let* () = session#click_on ~selector:(Printf.sprintf "#type%d_4" i) in
    let* () =
      force_fill_with session ~selector:(Printf.sprintf "#q%d" i) question
    in
    (* the first child is the button that inserts a list at the beginning *)
    let list_selector l =
      Printf.sprintf "#qq%d .answers_lists > :nth-child(%d)" i (l + 2)
    in
    (* The first click also makes the text field above lose the focus:
       it must not be lost. *)
    let* () =
      Lwt_list.iter_s
        (fun _ ->
          click_first session ~selector:(Printf.sprintf "#qq%d .add_list" i))
        lists
    in
    (* remove the default list, which is now the last one *)
    let* () =
      click_first session
        ~selector:(list_selector (List.length lists) ^ " .remove_list")
    in
    (* new lists have one candidate *)
    let* () =
      Lwt_list.iteri_s
        (fun l (_, candidates) ->
          Lwt_list.iter_s
            (fun _ ->
              click_first session ~selector:(list_selector l ^ " .add_candidate"))
            (List.tl candidates))
        lists
    in
    let* () =
      Lwt_list.iteri_s
        (fun l (name, candidates) ->
          Lwt_list.iteri_s
            (fun c x ->
              force_fill_with session
                ~selector:
                  (Printf.sprintf "%s > :nth-child(%d) input" (list_selector l)
                     (c + 1))
                x)
            (name :: candidates))
        lists
    in
    session#click_on ~selector:(Printf.sprintf "#qq%d" i)

  let set_blank session i blank =
    (* blank vote is allowed by default *)
    if blank then Lwt.return_unit
    else session#click_on ~selector:(Printf.sprintf "#blank%d" i)

  let set_question session q i =
    let* () = session#click_on ~selector:(Printf.sprintf "#qq%d" i) in
    match q with
    | Select { question; min; max; blank; answers } ->
        let* () = set_question_and_answers session i ~kind:1 question answers in
        let* () =
          fill_with_num session ~selector:(Printf.sprintf "#selm%d" i) min
        in
        let* () =
          fill_with_num session ~selector:(Printf.sprintf "#selM%d" i) max
        in
        set_blank session i blank
    | Schulze { question; blank; answers } ->
        (* "Sort propositions" *)
        let* () = set_question_and_answers session i ~kind:2 question answers in
        (* "Condorcet-Schulze method" *)
        let* () = session#click_on ~selector:(Printf.sprintf "#sort%d_1" i) in
        set_blank session i blank
    | Stv { question; blank; answers } ->
        (* "Sort propositions" *)
        let* () = set_question_and_answers session i ~kind:2 question answers in
        (* "Single Transferable Vote", with the default number of seats (1) *)
        let* () = session#click_on ~selector:(Printf.sprintf "#sort%d_2" i) in
        set_blank session i blank
    | Majority_judgment { question; blank; answers } ->
        (* "Grade propositions", with the default grades (there are 3) *)
        let* () = set_question_and_answers session i ~kind:3 question answers in
        set_blank session i blank
    | Lists { question; lists } ->
        set_question_and_lists session i question lists

  let rec repeat session ~selector ~accept =
    let* elements = session#get_elements ~selector in
    match elements with
    | [] -> Lwt.return_unit
    | e :: _ ->
        let* () = session#click e in
        let* () = accept () in
        repeat session ~selector ~accept

  let set_questions session =
    Printf.printf "    Setting questions...\n%!";
    let* () = session#click_on ~selector:"#tab_questions" in
    let* () =
      (* remove all questions *)
      repeat session ~selector:".remove_question" ~accept:(fun () ->
          session#accept)
    in
    let* () =
      Lwt_list.iter_s
        (fun _ ->
          let* elements = session#wait_for_elements ~selector:".add_question" in
          match elements with
          | [] -> Lwt.fail @@ Failure "could not find .add_question"
          | e :: _ ->
              let* () = session#click e in
              (* remove all answers *)
              repeat session ~selector:".remove_answer" ~accept:(fun () ->
                  Lwt.return_unit))
        config.questions
    in
    let* () =
      Lwt_list.iteri_s
        (fun i q -> set_question session q (i + 1))
        config.questions
    in
    Lwt.return_unit

  let set_voters session voters =
    Printf.printf "    Setting voters...\n%!";
    let* () = session#click_on ~selector:"#tab_voters" in
    let* () =
      session#fill_with ~selector:"textarea" (String.concat "\n" voters)
    in
    session#click_on ~selector:"#add_voters"

  let add_trustee session { name; email } =
    let* () = session#click_on ~selector:".new_trustee .ins_sym" in
    let* () = session#fill_with ~selector:"#add_trustee_popup #inp1" email in
    let* () = session#fill_with ~selector:"#add_trustee_popup #inp2" name in
    session#click_on ~selector:"#add_trustee_popup button:nth-child(2)"

  let collect_trustee_links session trustees =
    let* elements = session#wait_for_elements ~selector:"button.send_link" in
    List.combine trustees elements
    |> Lwt_list.map_s (fun ((t : trustee), e) ->
        let* () = session#click e in
        let* () = session#accept in
        let* () = Lwt_unix.sleep 1. in
        let x = Emails.parse Config.emails in
        match Emails.extract_trustee_link x t.email with
        | Some x -> x |> Netencoding.QuotedPrintable.decode |> Lwt.return
        | None | (exception _) ->
            Printf.ksprintf failwith "failed to retrieve link for %s" t.email)

  (* Leave a field so that its change event is fired. Do not click
     somewhere for that: depending on the window size, the click may
     land on a button. *)
  let blur (session : Webdriver.helpers) id =
    let* _ =
      session#execute ~script:"document.getElementById(arguments[0]).blur();"
        ~args:[ `String id ]
    in
    session#implicit_wait

  let set_trustees session { mode; trustees } =
    Printf.printf "    Setting trustees...\n%!";
    let* () = session#click_on ~selector:"#tab_trustees" in
    let* () = session#click_on ~selector:"#new_board" in
    let* () =
      match trustees with
      | [] -> Lwt.return_unit
      | _ -> Lwt_list.iter_s (add_trustee session) trustees
    in
    (* switch to threshold mode after adding trustees, to check that
       they are kept *)
    let* () =
      match mode with
      | Basic -> Lwt.return_unit
      | Threshold _ -> session#click_on ~selector:"#thresh"
    in
    let* () =
      match mode with
      | Basic -> Lwt.return_unit
      | Threshold t ->
          let* () =
            session#fill_with ~selector:"#thresh_val" (string_of_int t)
          in
          blur session "thresh_val"
    in
    let* () = session#click_on ~selector:"#trustee_proc_but button" in
    let* () = session#accept in
    match trustees with
    | [] ->
        let* () = session#accept in
        Lwt.return_nil
    | _ -> collect_trustee_links session trustees

  let set_credentials session nvoters =
    Printf.printf "    Setting credentials...\n%!";
    let* () = session#click_on ~selector:"#tab_credentials" in
    match config.registrar with
    | None ->
        let* () = session#click_on ~selector:"#rad_serv" in
        let* () = session#click_on ~selector:"#generate_on_server" in
        let* () = Lwt_unix.sleep (float_of_int nvoters *. 0.01) in
        let* () = session#click_on ~selector:"#tab_credentials" in
        let* () = session#click_on ~selector:"a[download]" in
        Lwt.return_none
    | Some { name; ext } -> (
        let* () = session#click_on ~selector:"#rad_ext" in
        let* () = session#fill_with ~selector:"#cred_auth_name_inp" name in
        let* () = blur session "cred_auth_name_inp" in
        match ext with
        | None -> (
            let* x = session#wait_for_elements ~selector:"#cred_link_target" in
            match x with
            | [ x ] -> (
                let* x =
                  session#execute ~script:"return arguments[0].textContent"
                    ~args:[ Webdriver.json_of_element x ]
                in
                match x with
                | Some (`String x) -> Lwt.return_some @@ `Link x
                | _ -> assert false)
            | _ -> assert false)
        | Some ext -> (
            let* () = session#click_on ~selector:"#extern_server_chk" in
            let* () =
              session#fill_with ~selector:"#extern_server_server" ext.server
            in
            let* () =
              session#fill_with ~selector:"#extern_server_operator" ext.operator
            in
            let* () = session#click_on ~selector:"#extern_server_set" in
            let* () = session#click_on ~selector:"#extern_server_initiate" in
            let* () = Lwt_unix.sleep 1. in
            let x = Emails.parse Config.emails in
            match Emails.extract_credop x ext.operator with
            | Some x -> Lwt.return_some @@ `Credop x
            | None ->
                Lwt.fail
                @@ Failure "failed to retrieve credential operator interface"))

  let set_authentication session =
    Printf.printf "    Setting authentication...\n%!";
    let* () = session#click_on ~selector:"#tab_authentication" in
    match config.auth with Email -> session#click_on ~selector:"#auth0"

  let validate_election session =
    Printf.printf "  Validating election...\n%!";
    let* () = session#click_on ~selector:"#tab_openclose" in
    session#click_on ~selector:"button"

  (* wait until there are [n] elements matching [selector] *)
  let wait_for_count (session : Webdriver.helpers) selector n =
    let script = "return document.querySelectorAll(arguments[0]).length;" in
    Webdriver.poll ~what:(Printf.sprintf "%d elements matching %s" n selector)
      (fun () ->
        let* x = session#execute ~script ~args:[ `String selector ] in
        Lwt.return (if x = Some (`Int n) then Some () else None))

  let logout session =
    Printf.printf "  Logging out...\n%!";
    session#click_on ~selector:"#logout_direct"

  (* Trustees must check later that the fingerprint shown when their key
     is generated is published by the server *)
  let get_fingerprint (session : Webdriver.helpers) =
    let@ e =
      session#with_single_element ~selector:"#public_key_fingerprint" ()
    in
    let* x =
      session#execute ~script:"return arguments[0].textContent"
        ~args:[ Webdriver.json_of_element e ]
    in
    match x with
    | Some (`String x) -> Lwt.return x
    | _ -> failwith "could not read the fingerprint of the public key"

  let check_fingerprints id fingerprints =
    if fingerprints = [] then Lwt.return_unit
    else (
      Printf.printf "  Checking the public keys of trustees...\n%!";
      let@ session = Webdriver.with_session ~headless ~url:webdriver () in
      let session = new Webdriver.helpers session in
      let* () =
        session#navigate_to (Printf.sprintf "%s/election#%s" belenios id)
      in
      let selector = ".home-audit__trustee-fingerprint" in
      let* _ = session#wait_for_elements ~selector in
      let* x =
        session#execute
          ~script:
            (Printf.sprintf
               {|return [...document.querySelectorAll("%s")].map(x => x.textContent);|}
               selector)
          ~args:[]
      in
      let published =
        match x with
        | Some (`List xs) ->
            List.filter_map (function `String x -> Some x | _ -> None) xs
        | _ -> []
      in
      let () =
        List.iter
          (fun x ->
            if not (List.mem x published) then
              Printf.ksprintf failwith
                "fingerprint %s of a trustee's public key is not published" x)
          fingerprints
      in
      Lwt.return_unit)

  let setup_trustee_basic link =
    Printf.printf "    Setting up trustee (basic)...\n%!";
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let* () = session#navigate_to link in
    let* () = Config.(session#set_window_rect ~width ~height ()) in
    let* () = close_cookie_disclaimer_if_needed session in
    let* () = session#click_on ~selector:"#generate_key" in
    let* x = session#wait_for_elements ~selector:"#private_key" in
    match x with
    | [ x ] -> (
        let* () = session#click x in
        let* x =
          session#execute ~script:"return arguments[0].href"
            ~args:[ Webdriver.json_of_element x ]
        in
        match x with
        | Some (`String x) ->
            let private_key = decode_data_uri x in
            let* fingerprint = get_fingerprint session in
            let* () = session#scrollIntoView "submit_public_key" in
            let* () = session#click_on ~selector:"#submit_public_key" in
            Lwt.return (private_key, fingerprint)
        | _ -> assert false)
    | _ -> assert false

  let setup_trustee_threshold (session : Webdriver.helpers) link =
    Printf.printf "    Setting up trustee (threshold)...\n%!";
    let switch_window () =
      let* windows = session#get_windows in
      let* b =
        Lwt.try_bind
          (fun () ->
            Lwt_list.find_s
              (fun w ->
                let* () = session#switch_to_window w in
                let* url = session#get_url in
                Lwt.return (url = link))
              windows)
          (fun _ -> Lwt.return_true)
          (function Not_found -> Lwt.return_false | e -> Lwt.reraise e)
      in
      if b then Lwt.return_unit
      else Printf.ksprintf failwith "could not find window open at %s" link
    in
    let* _ =
      let script = Printf.sprintf {|window.open("%s", "_blank")|} link in
      session#execute ~script ~args:[]
    in
    let* () = Lwt_unix.sleep 1. in
    let* () = switch_window () in
    let* () = close_cookie_disclaimer_if_needed session in
    let* () = session#click_on ~selector:"#generate_key" in
    let* key_and_fingerprint =
      let* x = session#wait_for_elements ~selector:"#private_key" in
      match x with
      | [ x ] -> (
          let* () = session#scrollIntoView "private_key" in
          let* () = session#click x in
          let* x =
            session#execute ~script:"return arguments[0].href"
              ~args:[ Webdriver.json_of_element x ]
          in
          match x with
          | Some (`String x) ->
              let private_key = decode_data_uri x in
              let* fingerprint = get_fingerprint session in
              let* () = session#scrollIntoView "submit_public_key" in
              let* () = session#click_on ~selector:"#submit_public_key" in
              Lwt.return (private_key, fingerprint)
          | _ -> assert false)
      | _ -> assert false
    in
    let wait () =
      let* () = switch_window () in
      let* _ = session#wait_for_elements ~selector:"#pedersen_done" in
      Lwt.return_unit
    in
    Lwt.return (key_and_fingerprint, wait)

  let set_private_key session private_key =
    let* () = Lwt_unix.sleep 1. in
    let script =
      {|
        const x = document.getElementById("private_key");
        x.value = arguments[0];
        x.dispatchEvent(new Event("change"));
        return true;
      |}
    in
    let* x = session#execute ~script ~args:[ `String private_key ] in
    match x with
    | Some (`Bool true) -> Lwt.return_unit
    | _ -> failwith "setting #private_key failed"

  let setup_registrar = function
    | None -> Lwt.return_none
    | Some (`Link link) ->
        Printf.printf "    Setting up registrar...\n%!";
        let@ session = Webdriver.with_session ~headless ~url:webdriver () in
        let session = new Webdriver.helpers session in
        let* () = session#navigate_to link in
        let* () = Config.(session#set_window_rect ~width ~height ()) in
        let* () = close_cookie_disclaimer_if_needed session in
        let* () = session#scrollIntoView "generate" in
        let* () = session#click_on ~selector:"#generate" in
        let* creds =
          let* () = session#scrollIntoView "creds" in
          let* x = session#get_elements ~selector:"#creds" in
          match x with
          | [ x ] -> (
              let* () = session#click x in
              let* x =
                session#execute ~script:"return arguments[0].href"
                  ~args:[ Webdriver.json_of_element x ]
              in
              match x with
              | Some (`String x) ->
                  decode_data_uri x |> Yojson.Safe.from_string |> Lwt.return
              | _ -> assert false)
          | _ -> assert false
        in
        let* () = session#scrollIntoView "submit" in
        let* () = session#click_on ~selector:"#submit" in
        Lwt.return_some @@ Creds creds
    | Some (`Credop (server, uuid, key)) ->
        Lwt.return_some @@ Credop { server; uuid; key }

  let with_admin ?id () f =
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let url = Printf.sprintf "%s" belenios in
    let* () = session#navigate_to url in
    let* () = Config.(session#set_window_rect ~width ~height ()) in
    let* () = login session in
    let* () =
      match id with
      | None -> Lwt.return_unit
      | Some id ->
          let url = Printf.sprintf "%s/admin#%s" belenios id in
          session#navigate_to url
    in
    f session

  let setup_election () =
    let nvoters = List.length config.voters in
    let* id, trustee_links =
      let@ session = with_admin () in
      let* election_id = create_new_election session in
      Printf.printf "    Election ID: %s\n%!" election_id;
      let* () =
        set_name_and_description session ~name:"Test election"
          ~description:"Automatic test election"
      in
      let* () =
        match config.logo with
        | None -> Lwt.return_unit
        | Some logo -> set_logo session logo
      in
      let* () = set_questions session in
      let* () = set_voters session config.voters in
      let* links = set_trustees session config.trustees in
      let* () = logout session in
      Lwt.return (election_id, links)
    in
    let* private_keys, fingerprints =
      Lwt.map List.split
      @@
      match config.trustees.mode with
      | Basic -> Lwt_list.map_s setup_trustee_basic trustee_links
      | Threshold _ ->
          let@ session = Webdriver.with_session ~headless ~url:webdriver () in
          let session = new Webdriver.helpers session in
          let* () = Config.(session#set_window_rect ~width ~height ()) in
          let* xs =
            Lwt_list.map_s (setup_trustee_threshold session) trustee_links
          in
          let private_keys, waiters = List.split xs in
          let* () = Lwt_list.iter_s (fun x -> x ()) waiters in
          Lwt.return private_keys
    in
    let* () =
      let@ session = with_admin ~id () in
      Printf.printf "    Validating board...\n%!";
      let* () = session#click_on ~selector:"#tab_trustees" in
      let* () = session#click_on ~selector:"#validate_board" in
      let* () = session#accept in
      logout session
    in
    let* registrar =
      let@ session = with_admin ~id () in
      set_credentials session nvoters
    in
    let* private_creds = setup_registrar registrar in
    let* () =
      let@ session = with_admin ~id () in
      let* () = set_authentication session in
      let* () = validate_election session in
      let* () = logout session in
      Lwt.return_unit
    in
    let* () = check_fingerprints id fingerprints in
    Lwt.return
      {
        id;
        private_keys = List.combine private_keys trustee_links;
        private_creds;
      }

  (* this uses the trustee page without its hash: the private key file
     leads to the page of the trustee, without being asked again *)
  let acknowledge_election uuid (private_key, link) =
    Printf.printf "  Acknowledging election...\n%!";
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let bare_link =
      match String.index_opt link '#' with
      | Some i -> String.sub link 0 i
      | None -> link
    in
    let* () = session#navigate_to bare_link in
    let* () = set_private_key session private_key in
    let* () =
      session#click_on ~selector:(Printf.sprintf "#acknowledge_%s" uuid)
    in
    let* () = session#accept in
    let* _ =
      session#wait_for_elements
        ~selector:(Printf.sprintf "#acknowledged_%s" uuid)
    in
    Lwt.return_unit

  let open_election id ~missing =
    Printf.printf "  Opening election...\n%!";
    let@ session = with_admin ~id () in
    let* () = session#click_on ~selector:"#tab_trustees" in
    let* () = wait_for_count session "tr.not_acknowledged" missing in
    let* () = session#click_on ~selector:"#tab_openclose" in
    let* () = session#click_on ~selector:"button" in
    (* opening asks for a confirmation if some trustees have not
       acknowledged the election *)
    let* () = if missing > 0 then session#accept else Lwt.return_unit in
    let* _ = session#wait_for_elements ~selector:"#election_state.open" in
    logout session

  let do_partial_decryption uuid (private_key, link) =
    Printf.printf "  Computing partial decryption...\n%!";
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let* () = session#navigate_to link in
    let* () = set_private_key session private_key in
    let* () = session#click_on ~selector:(Printf.sprintf "#decrypt_%s" uuid) in
    let* () = session#scrollIntoView "do_decrypt" in
    let* () = session#click_on ~selector:"#do_decrypt" in
    let* () = session#scrollIntoView "submit_data" in
    let* () = session#click_on ~selector:"#submit_data" in
    Lwt.return_unit

  (* In the shuffling step, select the trustee with the given address
     in the admin interface, so that they can shuffle. *)
  let select_shuffler id address =
    Printf.printf "  Selecting %s as shuffler...\n%!" address;
    let@ session = with_admin ~id () in
    let* () = session#click_on ~selector:"#tab_trustees" in
    (* run [selector] in the row of the table whose first cell is
       [address]; [action] is "click" (click on the first match if it is
       enabled) or "find" *)
    let script =
      {|
        const [address, selector, action] = arguments;
        for (const row of document.querySelectorAll("tr")) {
          if (row.cells.length > 1 && row.cells[0].textContent === address) {
            const x = row.querySelector(selector);
            if (!x || x.disabled) return false;
            if (action === "click") x.click();
            return true;
          }
        }
        return false;
      |}
    in
    let in_row ~what selector action =
      Webdriver.poll ~what (fun () ->
          let* x =
            session#execute ~script
              ~args:[ `String address; `String selector; `String action ]
          in
          Lwt.return (if x = Some (`Bool true) then Some () else None))
    in
    (* "Select this trustee" is the first button of the row *)
    let* () = in_row ~what:("select button for " ^ address) "button" "click" in
    (* it is replaced by "Send link" once the selection is recorded *)
    let* () =
      in_row ~what:("send link button for " ^ address) "button.send_link" "find"
    in
    logout session

  let do_shuffle id (private_key, link) =
    Printf.printf "  Computing shuffle...\n%!";
    let@ session = Webdriver.with_session ~headless ~url:webdriver () in
    let session = new Webdriver.helpers session in
    let* () = session#navigate_to link in
    let* () = set_private_key session private_key in
    let* () = session#click_on ~selector:(Printf.sprintf "#shuffle_%s" id) in
    let* () = session#click_on ~selector:"#do_shuffle" in
    let* () = session#click_on ~selector:"#submit_shuffle" in
    let* _ = session#wait_for_elements ~selector:"#success" in
    Lwt.return_unit

  (* Elections with non-homomorphic questions are shuffled by the
     server, then by each external trustee in turn. The admin
     interface finishes the shuffling step when it sees that all
     trustees have shuffled. *)
  let shuffle_election { id; private_keys; _ } =
    let non_homomorphic =
      List.exists
        (function
          | Schulze _ | Stv _ | Majority_judgment _ -> true
          | Select _ | Lists _ -> false)
        config.questions
    in
    if non_homomorphic && private_keys <> [] then (
      let* () =
        List.combine config.trustees.trustees private_keys
        |> Lwt_list.iter_s (fun ((t : trustee), x) ->
            let* () = select_shuffler id t.email in
            do_shuffle id x)
      in
      Printf.printf "  Finishing shuffling step...\n%!";
      let@ session = with_admin ~id () in
      let* () = session#click_on ~selector:"#tab_trustees" in
      (* Once shuffles are finished, the tab shows the decryption step,
         with a "Send link" button for each trustee (the shuffling step
         shows at most one, for the selected trustee). *)
      let n = List.length private_keys in
      let* () =
        Webdriver.poll ~what:"decryption step" (fun () ->
            let* xs = session#get_elements ~selector:"button.send_link" in
            Lwt.return (if List.length xs = n then Some () else None))
      in
      logout session)
    else Lwt.return_unit

  (* In Schulze questions (which must have at least 3 answers), all
     voters rank the first answer first and leave the others not ranked
     (see Vote.answer_question), so the result must be the first answer,
     then a tie between all the others. *)
  let check_schulze_results (session : Webdriver.helpers) =
    let ranks, tied =
      List.fold_left
        (fun ((ranks, tied) as accu) -> function
          | Schulze { answers; _ } -> (ranks + 2, tied + List.length answers - 1)
          | Select _ | Stv _ | Majority_judgment _ | Lists _ -> accu)
        (0, 0) config.questions
    in
    let check selector expected =
      let* xs = session#get_elements ~selector in
      let n = List.length xs in
      if n = expected then Lwt.return_unit
      else
        Lwt.fail
        @@ Failure
             (Printf.sprintf
                "unexpected Schulze result: %d \"%s\" instead of %d" n selector
                expected)
    in
    let* () = check ".schulze_explanation ~ ol > li" ranks in
    check ".schulze_explanation ~ ol > li li" tied

  (* Check the results that are lists of texts: compare, in the result of
     each question, the contents of the elements matching a selector
     with what is expected from the answers given by all voters (see
     Vote.answer_question). *)
  let check_text_results (session : Webdriver.helpers) =
    let check i selector expected =
      let* x =
        session#execute
          ~script:
            {|return Array.from(document.querySelectorAll(".result_question_item")[arguments[0]].querySelectorAll(arguments[1])).map(x => x.textContent);|}
          ~args:[ `Int i; `String selector ]
      in
      let expected = `List (List.map (fun x -> `String x) expected) in
      if x = Some expected then Lwt.return_unit
      else
        Printf.ksprintf failwith
          "unexpected result for question %d: %s instead of %s" (i + 1)
          (match x with None -> "nothing" | Some x -> Yojson.Safe.to_string x)
          (Yojson.Safe.to_string expected)
    in
    Lwt_list.iteri_s
      (fun i -> function
        | Select _ | Schulze _ -> Lwt.return_unit
        | Stv { answers; _ } ->
            (* the third answer is ranked first, and there is one seat *)
            check i ".stv_result ul > li" [ List.nth answers 2 ]
        | Majority_judgment { answers; _ } ->
            (* from best to worst grade: second, third and first answers *)
            check i ".majority_judgment_ranking > li"
              (List.map (List.nth answers) [ 1; 2; 0 ])
        | Lists { lists; _ } ->
            (* the second list is selected, without its last candidate *)
            let nvoters = string_of_int (List.length config.voters) in
            lists
            |> List.mapi (fun l (name, candidates) ->
                let last = List.length candidates - 1 in
                let votes selected = if selected then nvoters else "0" in
                name
                :: votes (l = 1)
                :: List.concat
                     (List.mapi
                        (fun c x -> [ x; votes (l = 1 && c <> last) ])
                        candidates))
            |> List.concat |> check i "td")
      config.questions

  let tally_election check ({ id; private_keys; _ } as e) =
    Printf.printf "  Tallying election %s...\n%!" id;
    let* () =
      let@ session = with_admin ~id () in
      let* () = session#click_on ~selector:"#tab_openclose" in
      let* () = session#click_on ~selector:"button" in
      let* () = session#click_on ~selector:"#tab_tally" in
      let* () = session#accept in
      logout session
    in
    let* () = shuffle_election e in
    let* () = Lwt_list.iter_s (do_partial_decryption id) private_keys in
    let@ session = with_admin ~id () in
    let* () = session#click_on ~selector:"#tab_page" in
    let* () = session#click_on ~selector:"a[target]" in
    let* () =
      let* windows = session#get_windows in
      let rec loop = function
        | [] -> Lwt.fail @@ Failure "did not find election window"
        | w :: ws ->
            let* () = session#switch_to_window w in
            let* url = session#get_url in
            if
              String.starts_with url
                ~prefix:(Printf.sprintf "%s/election#" belenios)
            then
              let* _ = session#wait_for_elements ~selector:".result_question" in
              (* the server and all trustees have acknowledged the
                 election *)
              let* () =
                wait_for_count session ".home-audit__acknowledged"
                  (List.length e.private_keys + 1)
              in
              let* () = check_schulze_results session in
              check_text_results session
            else loop ws
      in
      loop windows
    in
    let* () = session#close_window in
    let* () =
      let* windows = session#get_windows in
      match windows with
      | [ w ] -> session#switch_to_window w
      | _ -> Lwt.fail @@ Failure "not exactly 1 window"
    in
    let* () = check () in
    Printf.printf "  Deleting election %s...\n%!" id;
    let* () = session#click_on ~selector:"#tab_delete" in
    session#accept
end
