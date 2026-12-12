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
open Belenios
open Common

module type ELECTION_WITH_SK = sig
  module E : ELECTION

  val sk : E.G.Zq.t
end

type voter = (module ELECTION_WITH_SK)
type encrypted_ballot = { ballot : string; tracker : string }
type file = { filename : string; contents : string }

let check_credential (election : Election.t) credential =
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
  let* x = Cred.derive credential in
  match x with
  | Ok sk ->
      let module X = struct
        module E = W

        let sk = sk
      end in
      Lwt.return_ok (module X : ELECTION_WITH_SK)
  | Error e -> Lwt.return_error e

let encrypt_ballot voter plaintext =
  let open (val voter : ELECTION_WITH_SK) in
  let open E in
  let ballot = !+[%desc_of_group: _ ballot] (E.create_ballot ~sk plaintext) in
  { ballot; tracker = sha256_b64 ballot }

let format_tracker (election : Election.t) tracker =
  let open (val !I18n.gettext) in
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
                   td [ a ~a:[ a_href url_object ] [ code [ txt tracker ] ] ];
                 ];
             ];
         ])
  in
  let contents =
    let b = Buffer.create 1024 in
    Tyxml.Html.pp () (Format.formatter_of_buffer b) page;
    Buffer.contents b |> encode_data_uri ~charset:"UTF-8" ~mime_type:"text/html"
  in
  let filename =
    Printf.sprintf "tracker_%s_%s_%s.html"
      (remove_special_characters W.template.name)
      uuid_s
      (String.sub tracker_hex 0 8)
  in
  { filename; contents }
