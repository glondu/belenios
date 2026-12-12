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

(** Client-side operations of a voting booth. They do not depend on any user
    interface, and are shared with the JavaScript API (jslib). *)

open Belenios

module type ELECTION_WITH_SK = sig
  module E : ELECTION

  val sk : E.G.Zq.t
end

type voter = (module ELECTION_WITH_SK)
(** An election, with the secret key derived from the credential of a voter. *)

val check_credential :
  Election.t -> string -> (voter, [ `Invalid ]) result Lwt.t
(** This only checks the format of the credential, not that it belongs to the
    election. *)

type encrypted_ballot = { ballot : string; tracker : string }

val encrypt_ballot : voter -> plaintext -> encrypted_ballot
(** This is a long computation, and raises an exception if the plaintext does
    not match the questions. *)

type file = { filename : string; contents : string }

val format_tracker : Election.t -> string -> file
(** An HTML document that contains the given smart ballot tracker, as a data
    URI. *)
