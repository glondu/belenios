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

open Signatures
open Common_types
open Crypto_types

let trustee_keys trustees =
  trustees
  |> List.concat_map (function
    | `Single (t : _ basic_parameters) ->
        let k = t.verification_key.message.message in
        [ (t.cert.message.verification, k.public_key, k.name) ]
    | `Pedersen (t : _ threshold_parameters) ->
        Array.map2
          (fun (c : _ pedersen_cert) (k : _ threshold_verification_key) ->
            let k = k.message.message in
            (c.message.verification, k.public_key, k.name))
          t.certs t.verification_keys
        |> Array.to_list)
  |> Array.of_list

let count_trustees trustees =
  List.fold_left
    (fun accu x ->
      match x with
      | `Single _ -> accu + 1
      | `Pedersen p -> accu + Array.length p.verification_keys)
    0 trustees

let arrange_partial_decryptions trustees partial_decryptions =
  let n = count_trustees trustees in
  let tmp = Array.make n None in
  let () =
    List.iter
      (fun (x : _ partial_decryption) -> tmp.(x.message.owner - 1) <- Some x)
      partial_decryptions
  in
  let _, accu =
    List.fold_left
      (fun (i, accu) x ->
        match x with
        | `Single _ -> (i + 1, `Single tmp.(i) :: accu)
        | `Pedersen p ->
            p.verification_keys |> Array.mapi (fun j _ -> tmp.(i + j))
            |> fun x -> (i + Array.length x, `Pedersen x :: accu))
      (0, []) trustees
  in
  List.rev accu

exception CombinationError of combination_error

let compute_synthetic_factors_exc (type a b) trustees check partial_decryptions
    fold =
  List.map2
    (fun (x : (a, b) trustee_kind) y ->
      match (x, y) with
      | `Single x, `Single y -> (
          match y with
          | None -> raise (CombinationError MissingPartialDecryption)
          | Some y
            when check ~vk:x.cert.message.verification
                   ~pvk:x.verification_key.message.message.public_key y ->
              Shape.map (fun x -> x.factor) y.message.factors
          | _ -> raise (CombinationError InvalidPartialDecryption))
      | `Pedersen x, `Pedersen y ->
          let length = Array.length x.verification_keys in
          assert (length = Array.length y);
          let check ~vk ~pvk y =
            match y with None -> true | Some y -> check ~vk ~pvk y
          in
          let _invalid_partial_decryptions =
            let rec loop accu i =
              if i >= 0 then
                if
                  check ~vk:x.certs.(i).message.verification
                    ~pvk:x.verification_keys.(i).message.message.public_key
                    y.(i)
                then loop accu (i - 1)
                else (
                  y.(i) <- None;
                  loop (i :: accu) (i - 1))
              else accu
            in
            loop [] (length - 1)
          in
          let y = Array.mapi (fun i x -> (i + 1, x)) y in
          let rec take n i accu =
            if n > 0 then
              if i < length then
                match y.(i) with
                | _, None -> take n (i + 1) accu
                | id, Some y -> take (n - 1) (i + 1) ((id, y) :: accu)
              else raise (CombinationError NotEnoughPartialDecryptions)
            else accu
          in
          let pds_with_ids = take x.context.threshold 0 [] in
          fold pds_with_ids
      | _ -> invalid_arg "combine_factors")
    trustees
    (arrange_partial_decryptions trustees partial_decryptions)

let compute_synthetic_factors trustees check partial_decryptions fold =
  try Ok (compute_synthetic_factors_exc trustees check partial_decryptions fold)
  with CombinationError e -> Error e
