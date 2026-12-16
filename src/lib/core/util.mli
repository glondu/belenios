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

open Common_types
open Signatures
open Crypto_types

val trustee_keys : ('a, 'b) trustees -> ('a * 'a * string option) array
(** [trustee_keys trustees] returns, for each trustee in the order of their
    index (starting from 1), their verification key (that signs their messages),
    their public key share and their name. *)

val compute_synthetic_factors :
  ('a, 'b) trustee_kind list ->
  (vk:'a -> pvk:'a -> ('a, 'b) partial_decryption -> bool) ->
  ('a, 'b) partial_decryption list ->
  ((int * ('a, 'b) partial_decryption) list -> 'a shape) ->
  ('a shape list, combination_error) result
