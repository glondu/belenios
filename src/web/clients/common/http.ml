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

type response = { code : int; content : string }

let request ?(headers = []) ?body method_ url =
  let init = Fetch.empty_request_init () in
  init##._method :=
    Js.string
      (match method_ with
      | `GET -> "GET"
      | `POST -> "POST"
      | `PUT -> "PUT"
      | `DELETE -> "DELETE");
  init##.headers := Fetch.headers_of_list headers;
  Option.iter
    (fun body ->
      init##.body :=
        match body with
        | `String x -> Js.Unsafe.inject (Js.string x)
        | `Blob x -> Js.Unsafe.inject (x : File.blob Js.t))
    body;
  Lwt.catch
    (fun () ->
      let* x =
        Fetch.fetch_with_init (Js.string url) init
        |> Js_of_ocaml_lwt.Promise.to_lwt
      in
      let* content = x##text |> Js_of_ocaml_lwt.Promise.to_lwt in
      Lwt.return { code = x##.status; content = Js.to_string content })
    (function
      | Js_of_ocaml_lwt.Promise.Rejected _ ->
          Lwt.return { code = 0; content = "" }
      | e -> Lwt.reraise e)

let get ?headers url = request ?headers `GET url
