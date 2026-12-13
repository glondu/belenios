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

type session = { implicit_timeout : int; prefix : string; session : string }
type element = string
type window = string

let json_of_element x =
  `Assoc [ ("element-6066-11e4-a52e-4f735466cecf", `String x) ]

let encode_for_send_keys x =
  let b = Buffer.create (String.length x) in
  String.iter
    (function
      | '0' .. '9' as c ->
          (* Numpad0 .. Numpad9 *)
          let c = int_of_char c - int_of_char '0' in
          Buffer.add_utf_8_uchar b (Uchar.of_int (0xE01A + c))
      | c -> Buffer.add_char b c)
    x;
  Buffer.contents b

let get name = function `Assoc o -> List.assoc_opt name o | _ -> None
let get_value = get "value"

let get_sessionId x =
  let& x = get_value x in
  let& x = get "sessionId" x in
  match x with `String x -> Some x | _ -> None

exception Error of string * int * string

(* How long to wait for the page to settle, for an element or for a
   dialog, and how often to check. *)
let settle_timeout = 30.
let poll_interval = 0.1

let poll ?(timeout = settle_timeout) ~what f =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec loop () =
    let* x = f () in
    match x with
    | Some x -> Lwt.return x
    | None ->
        if Unix.gettimeofday () > deadline then
          Printf.ksprintf failwith "timeout while waiting for %s" what
        else
          let* () = Lwt_unix.sleep poll_interval in
          loop ()
  in
  loop ()

let () =
  Printexc.register_printer (function
    | Error (what, code, x) ->
        Some (Printf.sprintf "Webdriver.Error(%s, %d, %s)" what code x)
    | _ -> None)

let handle_reply what ((response : Cohttp.Response.t), x) =
  let* x = Cohttp_lwt.Body.to_string x in
  match Cohttp.Code.code_of_status response.status with
  | 200 -> (
      match Yojson.Safe.from_string x with
      | x -> Lwt.return x
      | exception _ ->
          Lwt.fail @@ Failure (Printf.sprintf "unexpected body in %s" what))
  | code -> Lwt.fail @@ Error (what, code, x)

let chunked = false (* mandatory for chromedriver *)
let headers = [ ("Content-Type", "application/json") ] |> Cohttp.Header.of_list
let body = "{}" |> Cohttp_lwt.Body.of_string

let start_session ~implicit_timeout ~headless ~url =
  let moz_options =
    let args = if headless then [ `String "-headless" ] else [] in
    `Assoc [ ("args", `List args) ]
  in
  let goog_options =
    let args = if headless then [ `String "headless" ] else [] in
    `Assoc [ ("args", `List args) ]
  in
  let body =
    `Assoc
      [
        ( "capabilities",
          `Assoc
            [
              ( "alwaysMatch",
                `Assoc
                  [
                    ("timeouts", `Assoc [ ("implicit", `Int implicit_timeout) ]);
                    (* keep dialogs open for the test to handle them *)
                    ("unhandledPromptBehavior", `String "ignore");
                    ("moz:firefoxOptions", moz_options);
                    ("goog:chromeOptions", goog_options);
                  ] );
            ] );
      ]
    |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
  in
  let url = Printf.sprintf "%s/session" url |> Uri.of_string in
  let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
  let* x = handle_reply "start_session" x in
  match get_sessionId x with
  | None -> Lwt.fail @@ Failure "unable to get sessionId"
  | Some x -> Lwt.return x

let stop_session ~url session =
  let url = Printf.sprintf "%s/session/%s" url session |> Uri.of_string in
  let* x = Cohttp_lwt_unix.Client.delete url in
  let* _ = handle_reply "stop_session" x in
  Lwt.return_unit

class webdriver { implicit_timeout; prefix; session } =
  let implicit_timeout_s = float_of_int implicit_timeout /. 1000. in
  let element_action action elementId =
    let url =
      Printf.sprintf "%s/session/%s/element/%s/%s" prefix session elementId
        action
      |> Uri.of_string
    in
    let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
    let* _ = handle_reply action x in
    Lwt.return_unit
  in
  let send_text elementId text =
    let body =
      `Assoc [ ("text", `String text) ]
      |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
    in
    let url =
      Printf.sprintf "%s/session/%s/element/%s/value" prefix session elementId
      |> Uri.of_string
    in
    let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
    let* _ = handle_reply "send_keys" x in
    Lwt.return_unit
  in
  let alert_present () =
    let url =
      Printf.sprintf "%s/session/%s/alert/text" prefix session |> Uri.of_string
    in
    let* response, body = Cohttp_lwt_unix.Client.get url in
    let* () = Cohttp_lwt.Body.drain_body body in
    Lwt.return (Cohttp.Code.code_of_status response.status = 200)
  in
  (* the page is idle when no request is in progress (see with_busy in
     the browser clients), or when a dialog is waiting for an answer *)
  let wait_idle () =
    let url =
      Printf.sprintf "%s/session/%s/execute/sync" prefix session
      |> Uri.of_string
    in
    let body () =
      `Assoc
        [
          ( "script",
            `String
              "return document.documentElement.getAttribute(\"data-busy\");" );
          ("args", `List []);
        ]
      |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
    in
    poll ~what:"the page to settle" (fun () ->
        let* alert = alert_present () in
        if alert then Lwt.return_some ()
        else
          let* response, x =
            Cohttp_lwt_unix.Client.post ~chunked ~headers ~body:(body ()) url
          in
          let* x = Cohttp_lwt.Body.to_string x in
          match Cohttp.Code.code_of_status response.status with
          | 200 -> (
              match get_value (Yojson.Safe.from_string x) with
              | Some (`String "0") | Some `Null | None -> Lwt.return_some ()
              | _ -> Lwt.return_none)
          | _ -> (* e.g. the page is being loaded *) Lwt.return_none)
  in
  let alert_action action =
    let* () =
      poll ~what:"a dialog" (fun () ->
          let* x = alert_present () in
          Lwt.return (if x then Some () else None))
    in
    let url =
      Printf.sprintf "%s/session/%s/alert/%s" prefix session action
      |> Uri.of_string
    in
    let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
    let* _ = handle_reply action x in
    let* () = Lwt_unix.sleep implicit_timeout_s in
    wait_idle ()
  in
  let get_elements_generic ~url ~selector =
    let body =
      `Assoc [ ("using", `String "css selector"); ("value", `String selector) ]
      |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
    in
    let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
    let* x = handle_reply "get_elements_generic" x in
    Lwt.return
    @@
    match get_value x with
    | Some (`List l) ->
        List.fold_left
          (fun accu x ->
            match x with
            | `Assoc [ ("element-6066-11e4-a52e-4f735466cecf", `String x) ] ->
                x :: accu
            | _ -> accu)
          [] l
        |> List.rev
    | _ -> []
  in
  object (self)
    method implicit_wait =
      let* () = Lwt_unix.sleep implicit_timeout_s in
      wait_idle ()

    method navigate_to url =
      let body =
        `Assoc [ ("url", `String url) ]
        |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
      in
      let url =
        Printf.sprintf "%s/session/%s/url" prefix session |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
      let* _ = handle_reply "navigate_to" x in
      self#implicit_wait

    method get_url =
      let url =
        Printf.sprintf "%s/session/%s/url" prefix session |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.get url in
      let* x = handle_reply "get_url" x in
      match x with
      | `Assoc [ ("value", `String url) ] -> Lwt.return url
      | _ -> Lwt.fail @@ Failure "could not get url"

    method get_elements ~selector =
      let url =
        Printf.sprintf "%s/session/%s/elements" prefix session |> Uri.of_string
      in
      get_elements_generic ~url ~selector

    method get_sub_elements element ~selector =
      let url =
        Printf.sprintf "%s/session/%s/element/%s/elements" prefix session
          element
        |> Uri.of_string
      in
      get_elements_generic ~url ~selector

    method accept = alert_action "accept"
    method click = element_action "click"
    method clear = element_action "clear"

    method send_keys elementId text =
      send_text elementId (encode_for_send_keys text)

    (* Select a file in a file input. The path must be absolute, and sent
       as is. *)
    method send_file elementId path = send_text elementId path

    method get_windows =
      let url =
        Printf.sprintf "%s/session/%s/window/handles" prefix session
        |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.get url in
      let* x = handle_reply "get_windows" x in
      Lwt.return
      @@
      match get_value x with
      | Some (`List x) ->
          List.filter_map (function `String x -> Some x | _ -> None) x
      | _ -> []

    method switch_to_window window =
      let body =
        `Assoc [ ("handle", `String window) ]
        |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
      in
      let url =
        Printf.sprintf "%s/session/%s/window" prefix session |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
      let* _ = handle_reply "switch_to_window" x in
      Lwt.return_unit

    method maximize_window =
      let url =
        Printf.sprintf "%s/session/%s/window/maximize" prefix session
        |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
      let* _ = handle_reply "maximize_window" x in
      Lwt.return_unit

    method set_window_rect ?width ?height ?x ?y () =
      let parameters =
        let f what x =
          match x with None -> [] | Some x -> [ (what, `Int x) ]
        in
        [ f "width" width; f "height" height; f "x" x; f "y" y ] |> List.flatten
      in
      let body =
        `Assoc parameters |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
      in
      let url =
        Printf.sprintf "%s/session/%s/window/rect" prefix session
        |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
      let* _ = handle_reply "set_window_rect" x in
      Lwt.return_unit

    method close_window =
      let url =
        Printf.sprintf "%s/session/%s/window" prefix session |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.delete url in
      let* _ = handle_reply "close_window" x in
      Lwt.return_unit

    method execute ~script ~args =
      let body =
        `Assoc [ ("script", `String script); ("args", `List args) ]
        |> Yojson.Safe.to_string |> Cohttp_lwt.Body.of_string
      in
      let url =
        Printf.sprintf "%s/session/%s/execute/sync" prefix session
        |> Uri.of_string
      in
      let* x = Cohttp_lwt_unix.Client.post ~chunked ~headers ~body url in
      let* x = handle_reply "execute" x in
      Lwt.return @@ get_value x
  end

class helpers session =
  object (self)
    inherit webdriver session

    method with_single_element :
        'a. selector:string -> unit -> (element -> 'a Lwt.t) -> 'a Lwt.t =
      fun ~selector () f ->
        let* x =
          let what = Printf.sprintf "exactly 1 element matching %s" selector in
          poll ~what (fun () ->
              let* x = self#get_elements ~selector in
              match x with [ x ] -> Lwt.return_some x | _ -> Lwt.return_none)
        in
        f x

    method wait_for_elements ~selector =
      let what = Printf.sprintf "elements matching %s" selector in
      poll ~what (fun () ->
          let* x = self#get_elements ~selector in
          Lwt.return (if x = [] then None else Some x))

    method fill_with ~selector text =
      let@ element = self#with_single_element ~selector () in
      let* () = self#click element in
      let* () = self#clear element in
      let* () = self#send_keys element text in
      self#implicit_wait

    method click_on ~selector =
      let@ element = self#with_single_element ~selector () in
      let* () = self#click element in
      self#implicit_wait

    method click_on_last_button =
      let* x = self#get_elements ~selector:"button" in
      match List.rev x with
      | x :: _ ->
          let* () = self#click x in
          self#implicit_wait
      | [] -> Lwt.fail @@ Failure "no buttons"

    method scrollIntoView id =
      let script =
        {|const target = document.getElementById(arguments[0]);
if (!target) return false;
target.scrollIntoView();
return true;|}
      in
      let args = [ `String id ] in
      let* x = self#execute ~script ~args in
      match x with
      | Some (`Bool true) -> Lwt.return_unit
      | _ -> Printf.ksprintf failwith "could not scroll #%s into view" id

    (* Wait until there is an image and it has been successfully loaded *)
    method wait_for_image ~selector =
      let script =
        {|const target = document.querySelector(arguments[0]);
return !!target && target.complete && target.naturalWidth > 0;|}
      in
      let args = [ `String selector ] in
      poll ~what:(Printf.sprintf "image %s" selector) (fun () ->
          let* x = self#execute ~script ~args in
          match x with
          | Some (`Bool true) -> Lwt.return_some ()
          | _ -> Lwt.return_none)
  end

let with_session ?(implicit_timeout = 500) ~headless ~url () f =
  let* session = start_session ~implicit_timeout ~headless ~url in
  let x = { implicit_timeout; prefix = url; session } in
  Lwt.finalize (fun () -> f x) (fun () -> stop_session ~url session)
