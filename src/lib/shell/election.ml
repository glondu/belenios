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

open Belenios_core

let get_version j =
  match j with
  | `Assoc o -> (
      match List.assoc_opt "version" o with
      | None -> 0
      | Some (`Int x) -> x
      | _ -> failwith "Election.of_string: invalid version")
  | _ -> failwith "Election.of_string: invalid data"

let get_uuid x =
  let j = Json.of_string x in
  match j with
  | `Assoc o -> (
      match List.assoc_opt "uuid" o with
      | Some (`String x) -> Uuid.of_string x
      | _ -> failwith "Election.get_uuid: invalid data")
  | _ -> failwith "Election.get_uuid: object expected"

type _ version = V2 : Belenios_v2.Question.question version

let compare_version (type t) (x : t version) (type u) (y : u version) :
    (t, u) Type.eq option =
  match (x, y) with V2, V2 -> Some Equal

type some_version = Version : 'a version -> some_version

let int_of_version (type t) (x : t version) = match x with V2 -> 2

let version_of_int = function
  | 2 -> Version V2
  | v -> Printf.ksprintf invalid_arg "unsupported version: %d" v

type versioned_template =
  | Template : 'a version * template -> versioned_template

let election_uuid_of_string_ballot x =
  let j = Json.of_string x in
  match j with
  | `Assoc o -> (
      match List.assoc_opt "election_uuid" o with
      | Some (`String x) -> Uuid.of_string x
      | _ -> failwith "election_uuid_of_string_ballot: invalid election_uuid")
  | _ -> failwith "election_uuid_of_string_ballot: invalid ballot"

let make_raw_election ~version template ~uuid ~group ~public_key =
  match version with
  | 2 -> (
      match template with
      | Template (V2, template) ->
          Belenios_v2.Election.make_raw_election template ~uuid ~group
            ~public_key)
  | n ->
      Printf.ksprintf invalid_arg "make_raw_election: unsupported version: %d" n

(** Helper functions *)

let has_nh_questions (Template (V2, e)) =
  Array.exists Belenios_v2.Question.is_nh_question e.questions

let get_complexity (Template (V2, e)) =
  Belenios_v2.Election.get_complexity e.questions

type t = (module ELECTION)
type ('a, 'b) u = (module ELECTION with type G.t = 'a and type G.Zq.t = 'b)

let t_of_yojson x =
  match get_version x with
  | 2 ->
      let module R = struct
        let raw_election = Json.to_string x
      end in
      let module X = Belenios_v2.Election.Make (R) () in
      (module X : ELECTION)
  | n ->
      Printf.ksprintf failwith "Election.of_string: unsupported version: %d" n

let yojson_of_t x =
  let module X = (val x : ELECTION) in
  X.json

let t_d = Desc.Core.custom "election" yojson_of_t t_of_yojson
let supported_crypto_versions = [ Version V2 ]

(** Computing checksums *)

let compute_checksums (type a b) (election : (a, b) u) trustees
    public_credentials ~acknowledgements ~shuffles ~encrypted_tally
    ~latest_encrypted_tally ~final =
  let module W = (val election) in
  let ec_public_credentials =
    Hash.hash_string (!+(public_credentials_d W.G.t_d) public_credentials)
  in
  let ec_num_voters = HMap.cardinal public_credentials in
  let ec_weights =
    let total, min, max =
      HMap.fold
        (fun _ (p : _ public_credential_props) (total, min, max) ->
          let w = Option.value ~default:Weight.one p.weight in
          let total = Weight.(total + w) in
          let min =
            match min with None -> Some w | Some w' -> Some (Weight.min w w')
          in
          let max =
            match max with None -> Some w | Some w' -> Some (Weight.max w w')
          in
          (total, min, max))
        public_credentials (Weight.zero, None, None)
    in
    if Weight.(compare total (of_int ec_num_voters)) = 0 then None
    else
      match (min, max) with
      | Some min, Some max -> Some { total; min; max }
      | _ -> failwith "inconsistent weights in credentials"
  in
  (* trustees are numbered from 1, in the order of [trustees] *)
  let acknowledgement i = List.assoc_opt i acknowledgements in
  let tc_of_basic i (k : _ basic_parameters) =
    let checksum =
      Hash.hash_string @@ W.G.to_string k.cert.message.verification
    in
    let name = k.verification_key.message.message.name in
    { checksum; name; acknowledgement = acknowledgement i }
  in
  let tc_of_pedersen i (p : _ threshold_parameters) : trustee_threshold_set =
    let trustees =
      List.combine (Array.to_list p.verification_keys) (Array.to_list p.certs)
      |> List.mapi
           (fun
             j
             ((key : _ threshold_verification_key), (cert : _ pedersen_cert))
           ->
             ({
                checksum =
                  Hash.hash_string @@ W.G.to_string cert.message.verification;
                name = key.message.message.name;
                acknowledgement = acknowledgement (i + j);
              }
               : trustee_checksum))
    in
    { trustees; threshold = p.context.threshold }
  in
  let trustees_basic, trustees_threshold, _ =
    List.fold_left
      (fun (basic, threshold, i) -> function
        | `Single k -> (tc_of_basic i k :: basic, threshold, i + 1)
        | `Pedersen p ->
            ( basic,
              tc_of_pedersen i p :: threshold,
              i + Array.length p.verification_keys ))
      ([], [], 1) trustees
  in
  let trustees_basic = List.rev trustees_basic
  and trustees_threshold = List.rev trustees_threshold in
  let find_trustee_name_by_id =
    let names =
      trustees
      |> List.map (fun (x : _ trustee_kind) ->
          match x with
          | `Single k -> [ k.verification_key.message.message.name ]
          | `Pedersen t ->
              Array.to_list t.verification_keys
              |> List.map (fun (x : _ threshold_verification_key) ->
                  x.message.message.name))
      |> List.flatten |> Array.of_list
    in
    fun id ->
      if 0 < id && id <= Array.length names then names.(id - 1)
      else failwith __FUNCTION__
  in
  let process_shuffles shuffles =
    List.map
      (fun (owner, checksum) ->
        ({
           checksum;
           name = find_trustee_name_by_id owner;
           acknowledgement = None;
         }
          : trustee_checksum))
      shuffles
  in
  let ec_shuffles =
    let& shuffles = shuffles in
    Some (process_shuffles shuffles)
  in
  {
    election = Hash.hash_yojson W.json;
    trustees_basic;
    trustees_threshold;
    public_credentials = ec_public_credentials;
    shuffles = ec_shuffles;
    encrypted_tally;
    latest_encrypted_tally;
    num_voters = ec_num_voters;
    weights = ec_weights;
    final;
  }
