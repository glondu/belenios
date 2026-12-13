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

(** HTTP requests, with the Fetch API of the browser *)

open Js_of_ocaml

type response = { code : int; content : string }
(** [code] is the HTTP status, or 0 if there has been no (complete) response,
    for example because of a network error. *)

val request :
  ?headers:(string * string) list ->
  ?body:[ `String of string | `Blob of File.blob Js.t ] ->
  [ `GET | `POST | `PUT | `DELETE ] ->
  string ->
  response Lwt.t

val get : ?headers:(string * string) list -> string -> response Lwt.t
