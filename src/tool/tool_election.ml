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

module type PARAMS = sig
  val file : string
end

module type S = sig
  val vote : string option -> int Shape.t array -> string Lwt.t
  val acknowledge : int -> string -> string Lwt.t
  val decrypt : int -> string -> string Lwt.t
  val tdecrypt : int -> string -> string -> string Lwt.t
  val compute_result : unit -> string Lwt.t
  val verify_ballot : string -> unit Lwt.t
  val verify : ?skip_ballot_check:bool -> unit -> unit Lwt.t
  val shuffle_ciphertexts : seed:string -> int -> string Lwt.t
  val checksums : unit -> string Lwt.t
  val compute_voters : (string * string) list -> string list Lwt.t
  val compute_ballot_summary : unit -> string Lwt.t
  val compute_encrypted_tally : unit -> (string * string) Lwt.t
end

let make file =
  let module Getters = Tool_election_data.MakeGetters (struct
    let file = file
  end) in
  let* raw_election = Getters.raw_election in
  let module W = (val !*Election.t_d raw_election) in
  let open W in
  let open Tool_election_data.Make (Getters) (W) in
  let module Trustees = (val Belenios.Trustees.get_by_version version) in
  let module P = Pki.Make (G) in
  let module C = Pki.MakeChannels (P) in
  let module Pedersen = Trustees.MakePedersen (C) in
  let module K = Trustees.MakeCombinator (G) in
  let check_trustees trustees =
    if not (K.check trustees) then failwith "invalid trustees"
    else if not G.(public_key =~ K.combine_keys trustees) then
      failwith "election public key does not match trustees"
  in
  (* Check trustee keys, if present *)
  let* () =
    let* trustees = trustees in
    match trustees with
    | Some trustees ->
        check_trustees trustees;
        Lwt.return_unit
    | None -> failwith "missing trustees"
  in
  let module X = struct
    let vote privcred choice =
      let sk =
        match privcred with
        | None -> failwith "missing private credential"
        | Some cred -> (
            match Cred.derive cred with
            | Ok x -> x
            | Error _ -> failwith "invalid private credential")
      in
      let b = E.create_ballot ~sk choice in
      assert (E.check_ballot b);
      Lwt.return (!+[%desc_of_group: _ ballot] b)

    let decrypt owner seed =
      let module P = Pki.Make (G) in
      let module KG = Trustees.MakeBasic (G) in
      let sk = P.derive_sk seed in
      let vk = G.(g **~ sk) in
      let pdk = KG.derive seed in
      let pvk = G.(g **~ pdk) in
      let* pks = Lazy.force pks in
      if Array.for_all (fun x -> not G.(x =~ pvk)) pks then
        failwith "your key is not present in trustees";
      let* () =
        let* x = Lazy.force shuffles_hash in
        match x with
        | None | Some [] ->
            if W.has_nh_questions then
              failwith
                "the election has non-homomorphic questions and no shuffles \
                 were found"
            else Lwt.return_unit
        | Some shuffles ->
            shuffles
            |> Lwt_list.iter_s (fun s ->
                Lwt_io.eprintlf "I: shuffle %s has been applied" s)
      in
      let* () =
        if W.has_nh_questions then
          Lwt_io.eprintl
            "I: you should check that your shuffle appears in the list of \
             applied shuffles"
        else Lwt.return_unit
      in
      let* tally, _ = Lazy.force encrypted_tally in
      let factor = E.compute_factor tally ~owner ~sk ~pdk in
      assert (E.check_factor tally ~vk ~pvk factor);
      Lwt.return @@ !+[%desc_of_group: _ partial_decryption] factor

    let tdecrypt owner key pdk =
      let* algorithm =
        let* trustees = trustees in
        match trustees with
        | Some trustees -> (
            match
              List.filter_map
                (function `Pedersen x -> Some x | _ -> None)
                trustees
            with
            | [ p ] -> Lwt.return p.context.algorithm
            | _ -> failwith "bad trustees")
        | None -> failwith "missing trustees"
      in
      let sk = P.derive_sk key and dk = P.derive_dk key in
      let vk = G.(g **~ sk) in
      let* pdk =
        C.recv ~algorithm Pedersen.xch_decryption_key dk vk
        @@ !*[%desc_of_group: sent_partial_decryption_key] pdk
      in
      let pdk = pdk.decryption_key in
      let pvk = G.(g **~ pdk) in
      let* trustees = trustees in
      (match trustees with
      | None -> failwith "trustees are missing"
      | Some ts ->
          if
            not
            @@ List.exists
                 (function
                   | `Single _ -> false
                   | `Pedersen t ->
                       Array.exists
                         (fun (x : _ threshold_verification_key) ->
                           G.(x.message.message.public_key =~ pvk))
                         t.verification_keys)
                 ts
          then failwith "your key is not present in threshold parameters");
      let* tally, _ = Lazy.force encrypted_tally in
      let factor = E.compute_factor tally ~owner ~sk ~pdk in
      assert (E.check_factor tally ~vk ~pvk factor);
      Lwt.return @@ !+[%desc_of_group: _ partial_decryption] factor

    let compute_result () =
      let* pds =
        let* x = Lazy.force pds in
        match x with
        | None -> failwith "missing partial decryptions"
        | Some x -> Lwt.return x
      in
      let factors =
        List.map (fun (_, x) -> !*[%desc_of_group: partial_decryption] x) pds
      in
      let* tally, sized = Lazy.force encrypted_tally in
      let sized = { sized with encrypted_tally = tally } in
      let* trustees = trustees in
      match trustees with
      | Some trustees -> (
          match E.compute_result sized factors trustees with
          | Ok result -> Lwt.return @@ !+(election_result_d result_d) result
          | Error e ->
              failwith (Belenios.Trustees.string_of_combination_error e))
      | None -> failwith "missing trustees"

    let verify_ballot raw_ballot =
      let* ballot_box =
        let* x = Lazy.force unverified_ballots in
        x
        |> List.map (fun (h, _, _, _) -> Hash.to_b64 h)
        |> SSet.of_list |> Lwt.return
      in
      let* x = pre_cast ballot_box raw_ballot in
      match x with
      | Error e ->
          Printf.ksprintf failwith "error: %s in ballot %s" (!+cast_error_d e)
            raw_ballot
      | Ok _ -> Lwt_io.eprintl "I: ballot is valid"

    let shuffles_check shuffles =
      let* rtally, _ = Lazy.force raw_encrypted_tally in
      let cc = E.extract_nh_ciphertexts rtally in
      let rec loop i cc ss =
        match ss with
        | (s, vk) :: ss ->
            if E.check_shuffle cc ~vk s then
              loop (i + 1) s.message.ciphertexts ss
            else Printf.ksprintf failwith "shuffle #%d failed tests" i
        | [] -> Lwt.return_unit
      in
      loop 0 cc shuffles

    let trustee_keys = Belenios.trustee_keys

    let string_of_trustee keys i =
      match keys.(i - 1) with
      | _, _, Some name -> Printf.sprintf "trustee %d (%s)" i name
      | _, _, None -> Printf.sprintf "trustee %d" i

    let acknowledge owner seed =
      let sk = P.derive_sk seed in
      let* trustees = trustees in
      let () =
        match trustees with
        | None -> failwith "missing trustees"
        | Some trustees ->
            let keys = trustee_keys trustees in
            let n = Array.length keys in
            if owner < 1 || owner > n then failwith "invalid trustee identifier"
            else
              let vk, _, _ = keys.(owner - 1) in
              if not G.(vk =~ g **~ sk) then
                failwith "this private key does not match this trustee"
      in
      E.create_acknowledgement ~owner ~sk
      |> !+[%desc_of_group: _ acknowledgement]
      |> Lwt.return

    let verify ?(skip_ballot_check = false) () =
      let* () = fsck () in
      let* trustees = trustees in
      (match trustees with
      | Some trustees -> check_trustees trustees
      | None -> failwith "missing trustees");
      let* () =
        (* also checks the credentials, even if there are no ballots *)
        let* x = Lazy.force public_creds_weights in
        match x with
        | Some _ -> Lwt.return_unit
        | None -> failwith "missing public credentials"
      in
      let* () =
        (* the certificate is present only if the credential protocol
           was used: there is none if credentials were generated by the
           server or by a third party *)
        let* x = Getters.get_credentials_certificate () in
        match x with
        | None -> Lwt_io.eprintl "I: no credentials certificate to check"
        | Some x ->
            let certificate = !*[%desc_of_group: _ credentials_certificate] x in
            let invalid what =
              Printf.ksprintf failwith "invalid credentials certificate: %s"
                what
            in
            let* setup_data = Getters.setup_data in
            let* num_creds =
              let* x = Lazy.force public_creds_weights in
              match x with
              | None -> failwith "missing public credentials"
              | Some (_, x) -> Lwt.return @@ SMap.cardinal x
            in
            let module C = Credentials_certificate (G) in
            if certificate.message.uuid <> uuid then invalid "wrong uuid"
            else if certificate.message.voter_list_length <> num_creds then
              invalid "wrong number of credentials"
            else if
              certificate.message.public_creds_hash <> setup_data.credentials
            then invalid "wrong public credentials"
            else if not (C.check certificate) then invalid "bad signature"
            else
              Lwt_io.eprintlf
                "I: credentials certificate is valid, it was issued by the \
                 credential authority with verification key %s"
                (G.to_string certificate.message.verification_key)
      in
      let* () =
        let* x = Lazy.force raw_ballots in
        match x with
        | Some _ ->
            let bs () =
              match skip_ballot_check with
              | false -> Lazy.force verified_ballots
              | true -> Lazy.force unverified_ballots
            in
            Lwt.try_bind bs (fun _ -> Lwt.return_unit) Lwt.reraise
        | None -> Lwt_io.eprintl "I: no ballots to check"
      in
      let* () =
        let* x = Getters.get_encrypted_tally () in
        match x with
        | Some (_, x) ->
            let* _, y = Lazy.force raw_encrypted_tally in
            if x.encrypted_tally <> y.encrypted_tally then
              failwith "encrypted tally failed verification"
            else if x.num_tallied <> y.num_tallied then
              failwith "wrong number of tallied ballots"
            else if Weight.compare x.total_weight y.total_weight <> 0 then
              failwith "wrong total weight of tallied ballots"
            else
              Lwt_io.eprintlf "I: fingerprint of encrypted tally is %s"
                (Hash.to_b64 x.encrypted_tally)
        | None -> Lwt.return_unit
      in
      let* () =
        let* x = Lazy.force raw_shuffles in
        match (x, trustees) with
        | None, _ -> Lwt_io.eprintl "I: no shuffles to check"
        | _, None -> failwith "missing trustees"
        | Some _, Some trustees ->
            let keys = trustee_keys trustees in
            let n = Array.length keys in
            let* shuffles =
              let* x = Lazy.force shuffles in
              match x with
              | Some shuffles -> Lwt.return shuffles
              | None -> failwith "missing shuffles"
            in
            let owners = List.map (fun (s, _) -> s.message.owner) shuffles in
            let* () = shuffles_check shuffles in
            (* ballot secrecy relies on at least one honest shuffler *)
            let* () =
              Lwt_list.iteri_s
                (fun j i ->
                  Lwt_io.eprintlf "I: shuffle #%d was made by %s" j
                    (string_of_trustee keys i))
                owners
            in
            let missing =
              List.init n (fun i -> i + 1)
              |> List.filter (fun i -> not (List.mem i owners))
            in
            if missing = [] then Lwt_io.eprintl "I: all trustees shuffled"
            else
              Lwt_io.eprintlf "I: no shuffle from %s"
                (missing
                |> List.map (string_of_trustee keys)
                |> String.concat ", ")
      in
      let* () =
        (* Event ordering (checked by fsck) ensures that partial
           decryptions follow EndShuffles iff there are shuffles *)
        let* shuffles = Lazy.force raw_shuffles in
        let* pds = Lazy.force pds in
        match (W.has_nh_questions, shuffles, pds) with
        | true, None, Some _ ->
            failwith
              "the election has non-homomorphic questions and partial \
               decryptions were found without shuffles"
        | false, Some _, _ ->
            failwith
              "the election has no non-homomorphic questions and shuffles were \
               found"
        | _ -> Lwt.return_unit
      in
      let* () =
        (* Check acknowledgements: at most one per trustee *)
        let* acks = Lazy.force acknowledgements in
        match (acks, trustees) with
        | None, _ -> Lwt.return_unit
        | _, None -> failwith "missing trustees"
        | Some acks, Some trustees ->
            let keys = trustee_keys trustees in
            let n = Array.length keys in
            let seen = Array.make n false in
            acks
            |> List.iter (fun (_, x) ->
                let ack = !*[%desc_of_group: _ acknowledgement] x in
                let i = ack.message.owner in
                if i < 1 || i > n then
                  Printf.ksprintf failwith
                    "acknowledgement from unknown trustee %d" i
                else if seen.(i - 1) then
                  Printf.ksprintf failwith
                    "duplicate acknowledgement from trustee %d" i
                else
                  let vk, _, _ = keys.(i - 1) in
                  if not (E.check_acknowledgement ~vk ack) then
                    Printf.ksprintf failwith
                      "invalid acknowledgement from trustee %d" i
                  else seen.(i - 1) <- true);
            Lwt.return_unit
      in
      let* () =
        (* Check each partial decryption, even if there is no result
           yet, and even if not needed to compute it (combining them
           ignores invalid ones from threshold trustees, and only
           keeps the last one of each trustee) *)
        let* pds = Lazy.force pds in
        match (pds, trustees) with
        | None, _ -> Lwt.return_unit
        | _, None -> failwith "missing trustees"
        | Some pds, Some trustees ->
            let keys = trustee_keys trustees in
            let n = Array.length keys in
            let seen = Array.make n false in
            let* tally, _ = Lazy.force encrypted_tally in
            pds
            |> List.iter (fun (_, x) ->
                let factor = !*[%desc_of_group: _ partial_decryption] x in
                let i = factor.message.owner in
                if i < 1 || i > n then
                  Printf.ksprintf failwith
                    "partial decryption from unknown trustee %d" i
                else if seen.(i - 1) then
                  Printf.ksprintf failwith
                    "duplicate partial decryption from trustee %d" i
                else
                  let vk, pvk, _ = keys.(i - 1) in
                  if not (E.check_factor tally ~vk ~pvk factor) then
                    Printf.ksprintf failwith
                      "invalid partial decryption from trustee %d" i
                  else seen.(i - 1) <- true);
            Lwt.return_unit
      in
      let* () =
        let* x = Lazy.force result in
        let* y = Lazy.force pds in
        match (x, trustees, y) with
        | None, _, _ -> Lwt_io.eprintl "I: no result to check"
        | _, None, _ -> failwith "missing trustees"
        | _, _, None -> failwith "no partial decryptions"
        | Some result, Some trustees, Some pds ->
            let factors =
              List.map
                (fun (_, x) -> !*[%desc_of_group: _ partial_decryption] x)
                pds
            in
            let* tally, sized = Lazy.force encrypted_tally in
            let sized = { sized with encrypted_tally = tally } in
            if not (E.check_result sized factors trustees result) then
              failwith "check_result failed"
            else Lwt.return_unit
      in
      Lwt_io.eprintl "I: all checks passed"

    let shuffle_ciphertexts ~seed owner =
      let* cc, _ = Lazy.force encrypted_tally in
      let cc = E.extract_nh_ciphertexts cc in
      let sk = P.derive_sk seed in
      let shuffle = E.shuffle_ciphertexts ~owner ~sk cc in
      Lwt.return @@ !+[%desc_of_group: _ shuffle] shuffle

    let checksums () =
      let* acknowledgements =
        let* x = Lazy.force acknowledgements in
        Option.value ~default:[] x
        |> List.map (fun (h, x) ->
            ((!*[%desc_of_group: _ acknowledgement] x).message.owner, h))
        |> Lwt.return
      in
      let* shuffles =
        let* x = Lazy.force raw_shuffles in
        match x with
        | None -> Lwt.return_none
        | Some x ->
            Lwt.return_some
            @@ List.map
                 (fun (h, x) ->
                   ((!*[%desc_of_group: _ shuffle] x).message.owner, h))
                 x
      in
      let* encrypted_tally, latest_encrypted_tally =
        try
          let* latest, x = Lazy.force encrypted_tally in
          let latest = Hash.hash_desc (encrypted_tally_d G.t_d) latest in
          Lwt.return (Some x.encrypted_tally, Some latest)
        with _ -> Lwt.return (None, None)
      in
      let* trustees =
        let* trustees_as_string = trustees_as_string in
        match trustees_as_string with
        | None -> failwith "missing trustees"
        | Some x -> Lwt.return @@ !*[%desc_of_group: _ trustees] x
      in
      let* public_credentials =
        let* x = Lazy.force raw_public_creds in
        match x with
        | None -> failwith "missing credentials"
        | Some x -> Lwt.return x
      in
      let* final = Getters.get_final () in
      Belenios.Election.compute_checksums
        (module W)
        trustees public_credentials ~acknowledgements ~shuffles ~encrypted_tally
        ~latest_encrypted_tally ~final
      |> !+election_checksums_d |> Lwt.return

    let compute_voters privcreds =
      let map =
        List.fold_left
          (fun accu (id, cred) ->
            match Cred.derive cred with
            | Error _ -> Printf.ksprintf failwith "invalid credential %s" cred
            | Ok x -> SMap.add G.(g **~ x |> to_string) id accu)
          SMap.empty privcreds
      in
      let* ballots = Lazy.force unverified_ballots in
      List.fold_left
        (fun accu (h, cred, _, _) ->
          match SMap.find_opt cred map with
          | None ->
              Printf.ksprintf failwith "Unknown public key in ballot %s"
                (Hash.to_b64 h)
          | Some id -> id :: accu)
        [] ballots
      |> Lwt.return

    let compute_ballot_summary () =
      let* x = Lazy.force unverified_ballots in
      x
      |> List.fold_left
           (fun accu (hash, _, weight, _) -> HMap.add hash { weight } accu)
           HMap.empty
      |> !+ballot_dynamic_records_d |> Lwt.return

    let compute_encrypted_tally () =
      let* et, sized = Lazy.force raw_encrypted_tally in
      Lwt.return
        ( !+(encrypted_tally_d G.t_d) et,
          !+(sized_encrypted_tally_d hash_d) sized )
  end in
  Lwt.return (module X : S)
