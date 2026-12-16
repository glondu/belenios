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

let getenv_int ~default x =
  match Sys.getenv_opt x with None -> default | Some x -> int_of_string x

module Config = struct
  let headless = Sys.getenv_opt "BELENIOS_HEADLESS" <> None
  let retries = getenv_int ~default:0 "BELENIOS_SCENARIO_RETRIES"
  let width = getenv_int ~default:1000 "BELENIOS_WINDOW_WIDTH"
  let height = getenv_int ~default:1000 "BELENIOS_WINDOW_HEIGHT"
  let webdriver = "http://127.0.0.1:4444"
  let belenios = "http://127.0.0.1:8001"
  let email_file = "_run/sendmail_fake"
  let tmpdir = ref None
end

let admin_of_string = function
  | "local" -> Admin.Local { username = "user1"; password = "RP91JMQkL6Lz" }
  | "demo" -> Admin.Demo { username = "admin" }
  | _ -> invalid_arg "admin_of_string"

let default_question =
  Admin.Select
    {
      question = "Question 1?";
      min = 1;
      max = 2;
      blank = true;
      answers = [ "Answer 1-1"; "Answer 1-2"; "Answer 1-3" ];
    }

let questions_of_string = function
  | "one" -> [ default_question ]
  | "two" ->
      [
        default_question;
        Admin.Select
          {
            question = "Question 2?";
            min = 0;
            max = 1;
            blank = false;
            answers = [ "Answer 2-1"; "Answer 2-2" ];
          };
      ]
  | "schulze" ->
      [
        Admin.Schulze
          {
            question = "Schulze question?";
            blank = true;
            answers = [ "Answer S-1"; "Answer S-2"; "Answer S-3" ];
          };
      ]
  | "stv" ->
      [
        Admin.Stv
          {
            question = "STV question?";
            blank = true;
            answers = [ "Answer V-1"; "Answer V-2"; "Answer V-3" ];
          };
      ]
  | "mj" ->
      [
        Admin.Majority_judgment
          {
            question = "Majority judgment question?";
            blank = true;
            answers = [ "Answer M-1"; "Answer M-2"; "Answer M-3" ];
          };
      ]
  | "lists" ->
      [
        Admin.Lists
          {
            question = "Lists question?";
            lists =
              [
                ("List L-1", [ "Candidate L-1-1"; "Candidate L-1-2" ]);
                ( "List L-2",
                  [ "Candidate L-2-1"; "Candidate L-2-2"; "Candidate L-2-3" ] );
                ("List L-3", [ "Candidate L-3-1" ]);
              ];
          };
      ]
  | _ -> invalid_arg "questions_of_string"

(* One scenario with a logo is enough. Any image that fits the limits
   will do. *)
let logo_of_string = function
  | "two" -> Some "src/web/static/avatar.png"
  | _ -> None

let is_simple = function Admin.Select _ -> true | _ -> false

let trustees : Admin.trustee list =
  [
    { name = "Alice Trustee"; email = "alice@example.org" };
    { name = "Bob Trustee"; email = "bob@example.org" };
  ]

let trustees_of_string = function
  | "none" -> Admin.{ mode = Basic; trustees = [] }
  | "basic" -> { mode = Basic; trustees }
  | "threshold" -> { mode = Threshold 1; trustees }
  | _ -> invalid_arg "trustees_of_string"

let registrar_of_string : _ -> Admin.registrar option = function
  | "none" -> None
  | "charlie" -> Some { name = "Charlie Registrar"; ext = None }
  | "david" ->
      Some
        {
          name = "David Registrar";
          ext =
            Some
              {
                server = Config.belenios ^ "/api/credentials/server";
                operator = "david@example.org";
              };
        }
  | _ -> invalid_arg "registrar_of_string"

let auth_of_string = function
  | "email" -> Admin.Email
  | _ -> invalid_arg "auth_of_string"

let monitor x =
  match !Config.tmpdir with
  | None -> Lwt.return_unit
  | Some tmpdir -> (
      let wdir = Filename.concat tmpdir "belenios-monitoring" in
      let* () =
        let* b = Lwt_unix.file_exists wdir in
        if not b then Lwt_unix.mkdir wdir 0o755 else Lwt.return_unit
      in
      let cmd = "belenios-tool" in
      let args =
        match x with
        | `Make_reference ->
            [|
              cmd;
              "monitor";
              "--url";
              Config.belenios;
              "--wdir";
              wdir;
              "--checkhash";
              "--hashref";
              "contrib/reference_template.json";
              "--outputref";
              Filename.concat wdir "reference.json";
            |]
        | `Monitor uuid ->
            [|
              cmd;
              "monitor";
              "--url";
              Config.belenios;
              "--wdir";
              wdir;
              "--checkhash";
              "--hashref";
              Filename.concat wdir "reference.json";
              "--uuid";
              uuid;
            |]
      in
      let* x = Lwt_process.exec (cmd, args) in
      match x with
      | WEXITED 0 -> Lwt.return_unit
      | _ -> failwith "monitoring failed")

let scenario admin logo questions nvoters trustees registrar auth =
  let voters = make_voters nvoters in
  let module Config = struct
    include Config

    let config = Admin.{ logo; questions; voters; trustees; registrar; auth }
    let admin = admin
    let emails = open_in_gen [ Open_creat ] 0o644 email_file
  end in
  let module Admin = Admin.Make (Config) in
  let* e = Admin.setup_election () in
  let check () = monitor (`Monitor e.id) in
  let* () = check () in
  Printf.printf "  Page of the election: %s/election#%s\n" Config.belenios e.id;
  let emails = Emails.parse Config.emails in
  let module Config = struct
    include Config

    let election_id = e.id
  end in
  let module Vote = Vote.Make (Config) in
  (* the first trustee acknowledges the election before the votes, and
     the others after, to mix acknowledgements with ballots *)
  let first_trustees, other_trustees =
    match e.private_keys with [] -> ([], []) | x :: xs -> ([ x ], xs)
  in
  let acknowledge trustees =
    let* () = Lwt_list.iter_s (Admin.acknowledge_election e.id) trustees in
    check ()
  in
  let* () = acknowledge first_trustees in
  let* () = Admin.open_election e.id ~missing:(List.length other_trustees) in
  let* () =
    Lwt_list.iteri_s
      (fun i voter ->
        let credential =
          match e.private_creds with
          | None | Some (Credop _) -> (
              match Emails.extract_credential emails voter with
              | Some x -> x
              | _ -> assert false)
          | Some (Creds (`Assoc o)) -> (
              match List.assoc_opt voter o with
              | Some (`String x) -> x
              | _ -> assert false)
          | _ -> assert false
        in
        let auth = match auth with Email -> Vote.auth_email ~username:voter in
        let* () =
          (* once, and only with simple questions because it does not
             depend on their types *)
          if i = 0 && List.for_all is_simple questions then
            Vote.vote_with_typo ~credential
          else Lwt.return_unit
        in
        let* () = Vote.vote ~voter ~credential ~auth in
        check ())
      voters
  in
  let* () = match auth with Email -> Lwt.return_unit in
  let* () = acknowledge other_trustees in
  let* () = Admin.tally_election check e in
  close_in Config.emails;
  Lwt.return_unit

(* Commands are run in the background: wait until they are ready before
   using them. *)
let wait_for_url ~what url =
  let url = Uri.of_string url in
  let@ () = Webdriver.poll ~timeout:60. ~what in
  Lwt.catch
    (fun () ->
      let* response, body = Cohttp_lwt_unix.Client.get url in
      let* () = Cohttp_lwt.Body.drain_body body in
      match Cohttp.Code.code_of_status response.status with
      | 200 -> Lwt.return_some ()
      | _ -> Lwt.return_none)
    (function Unix.Unix_error _ -> Lwt.return_none | e -> Lwt.reraise e)

let wait_for_server () =
  wait_for_url ~what:"the server" (Config.belenios ^ "/api/configuration")

let wait_for_webdriver () =
  wait_for_url ~what:"the webdriver" (Config.webdriver ^ "/status")

let with_cmd cmd f =
  Printf.printf "Running: %s\n%!" cmd;
  let p =
    let open Lwt_process in
    open_process_none ~stdin:`Dev_null ~stdout:`Dev_null ~stderr:`Dev_null
      (shell cmd)
  in
  let* () = Lwt_unix.sleep 1. in
  match p#state with
  | Running ->
      Lwt.finalize f (fun () ->
          p#terminate;
          let* _ = p#status in
          Lwt.return_unit)
  | Exited s ->
      let msg =
        match s with
        | WEXITED s -> Printf.sprintf "process exited with code %d" s
        | WSIGNALED s -> Printf.sprintf "process was killed by signal %d" s
        | WSTOPPED s -> Printf.sprintf "process was stopped by signal %d" s
      in
      Lwt.fail @@ Failure msg

let rec try_scenario n f =
  Printf.printf "Trying... (%d times left)\n%!" n;
  let t1 = Unix.gettimeofday () in
  Lwt.catch
    (fun () ->
      let* () = f () in
      let t2 = Unix.gettimeofday () in
      Printf.printf "Success in %f s\n%!" (t2 -. t1);
      Lwt.return_unit)
    (fun e ->
      let t2 = Unix.gettimeofday () in
      Printf.printf "Failure in %f s with %s\n%!" (t2 -. t1)
        (Printexc.to_string e);
      if n > 0 then try_scenario (n - 1) f else Lwt.reraise e)

let rec main = function
  | "tmpdir" :: dir :: xs ->
      Printf.printf "Setting tmpdir to %s\n%!" dir;
      Config.tmpdir := Some dir;
      let* () = wait_for_server () in
      let* () = monitor `Make_reference in
      main xs
  | "run" :: cmd :: xs -> with_cmd cmd (fun () -> main xs)
  | "scenario" :: admin :: questions :: nvoters :: trustees :: registrar :: auth
    :: xs ->
      Printf.printf "Running: scenario %s %s %s %s %s %s\n%!" admin questions
        nvoters trustees registrar auth;
      let admin = admin_of_string admin in
      let logo = logo_of_string questions in
      let questions = questions_of_string questions in
      let nvoters = int_of_string nvoters in
      let trustees = trustees_of_string trustees in
      let registrar = registrar_of_string registrar in
      let auth = auth_of_string auth in
      let* () = wait_for_server () in
      let* () = wait_for_webdriver () in
      let* () =
        try_scenario Config.retries (fun () ->
            scenario admin logo questions nvoters trustees registrar auth)
      in
      main xs
  | [] -> Lwt.return_unit
  | _ -> Lwt.fail @@ Failure "bad syntax"

let () = Lwt_main.run @@ main (Sys.argv |> Array.to_list |> List.tl)
