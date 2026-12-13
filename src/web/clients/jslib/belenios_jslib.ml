(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2012-2022 Inria                                           *)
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
open Js_of_ocaml_lwt
open Js_of_ocaml_tyxml
open Belenios
open Belenios_js.Common
open Belenios_js.Session

class type renderingFunctions = object
  method text : int -> Js.js_string Js.t -> Js.Unsafe.any Js.meth
  method bold : int -> Js.Unsafe.any Js.js_array Js.t -> Js.Unsafe.any Js.meth
  method italic : int -> Js.Unsafe.any Js.js_array Js.t -> Js.Unsafe.any Js.meth

  method link :
    int -> Js.js_string Js.t -> Js.js_string Js.t -> Js.Unsafe.any Js.meth

  method result : Js.Unsafe.any Js.js_array Js.t -> Js.Unsafe.any Js.meth
  method error : Js.js_string Js.t -> Js.Unsafe.any Js.meth
end

module type ELECTION_WITH_SK = sig
  module E : ELECTION

  val sk : E.G.Zq.t
end

type encryptedBallot_ = { ballot : string; tracker : string }

(* [voter] depends on [election], and [ballot] depends on [voter] *)
type engine_ = {
  mutable election : Election.t option;
  mutable voter : (module ELECTION_WITH_SK) option;
  mutable ballot : encryptedBallot_ option;
  mutable rejection : cast_error option; (* of [ballot], by the server *)
  mutable last_change : int;
}

class type initParams = object
  method root : Js.js_string Js.t Js.readonly_prop
end

class type encryptedBallot = object
  method ballot : Js.js_string Js.t Js.readonly_prop
  method tracker : Js.js_string Js.t Js.readonly_prop
end

class type tracker = object
  method filename : Js.js_string Js.t Js.readonly_prop
  method contents : Js.js_string Js.t Js.readonly_prop
end

class type engine = object
  method setElection : Js.js_string Js.t -> unit Js.meth
  method getFingerprint : Js.js_string Js.t Js.optdef Js.meth
  method setCredential : Js.js_string Js.t -> unit Promise.t Js.meth
  method encryptBallot : Js.Unsafe.any -> encryptedBallot Js.t Promise.t Js.meth
  method getEncryptedBallot : encryptedBallot Js.t Js.optdef Js.meth
  method getTrackerAsDownload : tracker Js.t Js.optdef Js.meth
  method submitBallot : unit Promise.t Js.meth

  method renderConfirmation :
    Dom_html.divElement Js.t ->
    Js.js_string Js.t Js.optdef ->
    unit Promise.t Js.meth
end

class type belenios = object
  method init : initParams Js.t -> unit Promise.t Js.meth
  method createEngine : engine Js.t Js.meth
  method getLanguage : Js.js_string Js.t Js.meth

  method markup :
    renderingFunctions Js.t -> Js.js_string Js.t -> Js.Unsafe.any Js.meth

  method setLogo : Js.js_string Js.t -> unit Js.meth
end

exception Invalid_credential
exception Cast_error of cast_error

(* Errors are reported as instances of the Error class of JavaScript *)
let error_of_exn e =
  let code, message =
    match e with
    | Invalid_credential -> (Some "INVALID_CREDENTIAL", "invalid credential")
    | Cast_error e ->
        ( (match e with
          | `UnexpectedResponse -> None
          | _ -> Some "BALLOT_REJECTED"),
          Belenios_ui.Confirmation.explain_cast_error !Belenios_js.I18n.gettext
            e )
    | Failure x -> (None, x)
    | e -> (None, Printexc.to_string e)
  in
  let error = new%js Js.error_constr (Js.string message) in
  Option.iter
    (fun x -> Js.Unsafe.set error (Js.string "code") (Js.string x))
    code;
  error

let promise_of_lwt f =
  Promise.make @@ fun ~resolve ~reject ->
  let@ () = Lwt.async in
  Lwt.try_bind f
    (fun x -> Lwt.return @@ resolve x)
    (fun e ->
      Lwt.return @@ reject @@ Promise.error_of_any @@ Js.Unsafe.inject
      @@ error_of_exn e)

(* Must be called when the state of the engine is about to change. The
   returned function must be called before storing the result of an
   asynchronous computation: it fails if there has been another change
   in the meantime. *)
let start_change e =
  let id = e.last_change + 1 in
  e.last_change <- id;
  e.rejection <- None;
  fun () ->
    if e.last_change <> id then failwith "interrupted by a more recent call"

let js_of_encrypted_ballot { ballot; tracker } : encryptedBallot Js.t =
  object%js
    val ballot = Js.string ballot
    val tracker = Js.string tracker
  end

let get_configuration () =
  let* x = Api.(get configuration `Nobody) in
  match x with
  | Ok (x, _) -> Lwt.return x
  | Error _ ->
      let open (val !Belenios_js.I18n.gettext) in
      failwith @@ s_ "Could not get server configuration!"

let makeEngine (e : engine_) : engine Js.t =
  object%js
    method setElection x =
      let _ : unit -> unit = start_change e in
      e.election <- None;
      e.voter <- None;
      e.ballot <- None;
      e.election <-
        (try Some (!*Election.t_d (Js.to_string x))
         with exn -> Js_error.(raise_ (of_error (error_of_exn exn))))

    method getFingerprint =
      match e.election with
      | None -> Js.undefined
      | Some election ->
          let module W = (val election) in
          Js.Optdef.return @@ Js.string @@ Hash.to_b64 W.fingerprint

    method setCredential cred =
      let@ () = promise_of_lwt in
      let check_change = start_change e in
      e.voter <- None;
      e.ballot <- None;
      let@ election cont =
        match e.election with
        | None -> failwith "setElection has not been called"
        | Some x -> cont x
      in
      let* () = Lwt_js.yield () in
      let module W = (val election) in
      let module Cred =
        Credential.Make
          (W.G)
          (struct
            type 'a t = 'a Lwt.t

            let return = Lwt.return
            let bind = Lwt.bind
            let pause = Lwt.pause
            let uuid = W.uuid
          end) in
      let* x = Cred.derive (Js.to_string cred) in
      check_change ();
      match x with
      | Ok sk ->
          let module X = struct
            module E = W

            let sk = sk
          end in
          e.voter <- Some (module X);
          Lwt.return_unit
      | Error `Invalid -> raise Invalid_credential

    method encryptBallot plaintext =
      let@ () = promise_of_lwt in
      let check_change = start_change e in
      e.ballot <- None;
      let@ voter cont =
        match e.voter with
        | None -> failwith "setCredential has not been called"
        | Some x -> cont x
      in
      let* () = Lwt_js.yield () in
      let open (val voter : ELECTION_WITH_SK) in
      let open E in
      let plaintext =
        Js._JSON##stringify plaintext |> Js.to_string |> !*plaintext_d
      in
      let* () = Lwt_js.yield () in
      let ballot =
        E.create_ballot ~sk plaintext |> !+[%desc_of_group: _ ballot]
      in
      let result = { ballot; tracker = sha256_b64 ballot } in
      check_change ();
      e.ballot <- Some result;
      Lwt.return @@ js_of_encrypted_ballot result

    method getEncryptedBallot =
      match e.ballot with
      | None -> Js.undefined
      | Some x -> Js.Optdef.return @@ js_of_encrypted_ballot x

    method getTrackerAsDownload =
      let open (val !Belenios_js.I18n.gettext) in
      let@ election cont =
        match e.election with None -> Js.undefined | Some x -> cont x
      in
      let@ tracker cont =
        match e.ballot with
        | None -> Js.undefined
        | Some { tracker; _ } -> cont tracker
      in
      let module W = (val election) in
      let uuid_s = Uuid.to_string W.uuid in
      let prefix = compute_prefix () in
      let tracker_hex = tracker |> Hash.of_b64 |> Hash.to_hex in
      let url = Printf.sprintf "%selection#%s\n" prefix uuid_s in
      let url_object =
        Printf.sprintf "%sapi/elections/%s/objects/%s" prefix uuid_s tracker_hex
      in
      let page =
        let open Tyxml.Html in
        html
          (head
             (title (txt @@ W.template.name ^^^ s_ "Smart ballot tracker"))
             [ meta ~a:[ a_charset "utf-8" ] () ])
          (body
             [
               h1 [ txt W.template.name ];
               table
                 [
                   tr
                     [
                       th [ txt @@ s_ "Election public URL" ];
                       td [ a ~a:[ a_href url ] [ txt url ] ];
                     ];
                   tr
                     [
                       th [ txt @@ s_ "Smart ballot tracker" ];
                       td
                         [ a ~a:[ a_href url_object ] [ code [ txt tracker ] ] ];
                     ];
                 ];
             ])
      in
      let contents =
        let b = Buffer.create 1024 in
        Tyxml.Html.pp () (Format.formatter_of_buffer b) page;
        Buffer.contents b
        |> encode_data_uri ~charset:"UTF-8" ~mime_type:"text/html"
        |> Js.string
      in
      let filename =
        Printf.sprintf "tracker_%s_%s_%s.html"
          (remove_special_characters W.template.name)
          uuid_s
          (String.sub tracker_hex 0 8)
        |> Js.string
      in
      let tracker : tracker Js.t =
        object%js
          val filename = filename
          val contents = contents
        end
      in
      Js.Optdef.return tracker

    method submitBallot =
      let@ () = promise_of_lwt in
      match (e.election, e.ballot) with
      | Some election, (Some { ballot; _ } as submitted) -> (
          let module W = (val election) in
          e.rejection <- None;
          let ballot = Json.of_string ballot in
          let* x = Belenios_js.Cast.post_ballot W.uuid ~ballot in
          match x with
          | Ok state ->
              let target = make_login_target ~state in
              Dom_html.window##.location##.href := Js.string target;
              Lwt.return_unit
          | Error `UnexpectedResponse -> raise (Cast_error `UnexpectedResponse)
          | Error error ->
              if e.ballot == submitted then e.rejection <- Some error;
              raise (Cast_error error))
      | _ -> failwith "election or ballot is missing"

    method renderConfirmation container authState =
      let@ () = promise_of_lwt in
      let@ election cont =
        match e.election with
        | None -> failwith "setElection has not been called"
        | Some x -> cont x
      in
      let result =
        match (Js.Optdef.to_option authState, e.rejection) with
        | Some state, _ -> `Get (Js.to_string state)
        | None, Some error -> `Rejected error
        | None, None -> failwith "there is no result to show"
      in
      container##.innerHTML := Js.string "";
      let* configuration = get_configuration () in
      let confirmation = Belenios_js.Cast.confirmation configuration election in
      let* content =
        match result with
        | `Rejected error -> Lwt.return @@ confirmation (Error error)
        | `Get state -> (
            let prefix = compute_prefix () in
            let url = Printf.sprintf "%sapi/cast-result/%s" prefix state in
            let* x = XmlHttpRequest.get url in
            Lwt.return
            @@
            match x.code with
            | 200 -> confirmation (!*Belenios_web_api.cast_result_d x.content)
            | _ ->
                let open (val !Belenios_js.I18n.gettext) in
                [ Tyxml_js.Html.txt @@ s_ "Session expired" ])
      in
      List.iter
        (fun x -> Dom.appendChild container (Tyxml_js.To_dom.of_node x))
        content;
      Lwt.return_unit
  end

let belenios : belenios Js.t =
  object%js
    method init (p : initParams Js.t) =
      let@ () = promise_of_lwt in
      let root = Js.to_string p##.root in
      relative_root := root;
      let dir = root ^ "static/" in
      let lang = get_language () |> Language.get in
      set_lang_in_html lang;
      Belenios_js.I18n.init ~dir ~component:"voter" ~lang

    method createEngine =
      makeEngine
        {
          election = None;
          voter = None;
          ballot = None;
          rejection = None;
          last_change = 0;
        }

    method getLanguage = Js.string (get_language ())

    method markup (p : renderingFunctions Js.t) x =
      let open Belenios_ui in
      let pp : _ Markup_light.rendering_functions =
        {
          text = (fun key x -> p##text key (Js.string x));
          italic = (fun key xs -> p##italic key (Js.array @@ Array.of_list xs));
          bold = (fun key xs -> p##bold key (Js.array @@ Array.of_list xs));
          link =
            (fun key ~target ~label ->
              p##link key (Js.string target) (Js.string label));
        }
      in
      try
        let xs = Markup_light.parse_html (Js.to_string x) in
        let xs = Markup_light.render pp xs in
        p##result (Js.array @@ Array.of_list xs)
      with _ -> p##error x

    method setLogo uuid = set_logo (Uuid.of_string (Js.to_string uuid))
  end

let () = Js.export "belenios" belenios
