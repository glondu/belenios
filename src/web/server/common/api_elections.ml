(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2012-2023 Inria                                           *)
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
open Belenios_storage_api
open Belenios_server_core
open Belenios_web_api
open Web_common
open Api_generic

let with_administrator token (metadata : metadata) f =
  match get_account_user token with
  | Some (a, _) when Accounts.check a metadata.owners -> f a
  | _ -> unauthorized

let get_external_trustees (metadata : metadata) =
  match metadata.trustees with
  | None -> Lwt.return_none
  | Some uuid -> (
      let@ s = Storage.T.with_transaction uuid in
      let* x = Storage.T.get s Trustees_metadata in
      match Lopt.get_value x with
      | None -> Lwt.return_none
      | Some x -> Lwt.return x.trustees)

let find_trustee_id token (metadata : metadata) =
  let* external_trustees = get_external_trustees metadata in
  match external_trustees with
  | None -> Lwt.return_none
  | Some external_trustees ->
      external_trustees
      |> List.find_mapi (fun i (t : external_trustee) ->
          if t.token = token then Some (i + 2) else None)
      |> Lwt.return

let find_trustee_private_key (metadata : metadata) trustee_id (type a b)
    (w : (a, b) group) =
  let module G = (val w) in
  match metadata.trustees with
  | None -> Lwt.return_none
  | Some uuid -> (
      let@ s = Storage.T.with_transaction uuid in
      let* x = Storage.T.get s (Trustees_private_keys G.spec) in
      match Lopt.get_value x with
      | None -> Lwt.return_none
      | Some keys ->
          let keys = Array.of_list keys in
          let i = trustee_id - 2 in
          if 0 <= i && i < Array.length keys then
            let@ algorithm cont =
              let* x = Storage.T.get s (Trustees G.spec) in
              match Lopt.get_value x with
              | None -> Lwt.return_none
              | Some xs ->
                  let rec loop i = function
                    | [] -> Lwt.return_none
                    | `Single _ :: xs -> loop (i - 1) xs
                    | `Pedersen (p : _ threshold_parameters) :: xs ->
                        let n = Array.length p.verification_keys in
                        if i < n then cont p.context.algorithm
                        else loop (i - n) xs
                  in
                  loop i xs
            in
            let private_key = keys.(i) in
            Lwt.return_some
              ({ algorithm; private_key } : _ tally_trustee_content)
          else Lwt.return_none)

let with_trustee token metadata f =
  let@ token = Option.unwrap unauthorized token.token in
  let* x = find_trustee_id token metadata in
  match x with Some trustee_id -> f trustee_id | None -> unauthorized

let get_election_status s =
  let* status_state = Web_persist.get_election_state s in
  let* d = Web_persist.get_election_dates s in
  let* authentication, sealed, trustees =
    let* m = Web_persist.get_election_metadata s in
    Lwt.return
      ( Api_drafts.authentication_of_auth_config m.auth_config,
        m.sealed = Some true,
        m.trustees )
  in
  let status_auto_archive_date =
    match status_state with
    | `Tallied ->
        let t = Option.value d.tally ~default:d.creation in
        Some (add_days t Defaults.days_to_archive)
    | _ -> None
  in
  let status_auto_delete_date =
    match status_state with
    | `Draft ->
        let t = d.creation in
        add_days t Defaults.days_to_delete
    | `Open | `Closed | `Shuffling | `EncryptedTally ->
        let t = Option.value d.finalization ~default:d.creation in
        add_days t Defaults.days_to_delete
    | `Tallied ->
        let t = Option.value d.tally ~default:d.creation in
        add_days t Defaults.(days_to_archive + days_to_delete)
    | `Archived ->
        let t = Option.value d.archive ~default:d.creation in
        add_days t Defaults.days_to_delete
  in
  Lwt.return
    {
      state = (status_state :> state);
      trustees;
      authentication;
      auto_archive_date = status_auto_archive_date;
      auto_delete_date = status_auto_delete_date;
      sealed;
    }

let get_partial_decryptions s w (metadata : metadata) =
  let@ () =
   fun cont ->
    let* state = Web_persist.get_election_state s in
    match state with
    | `EncryptedTally -> cont ()
    | _ -> Lwt.fail @@ Error `NotInExpectedState
  in
  let* pds = Public_archive.get_partial_decryptions s w in
  let* trustees = Public_archive.get_trustees s w in
  match Lopt.get_value trustees with
  | Some (_ :: trustees) ->
      let threshold =
        let rec loop (trustees : _ trustee_kind list) =
          match trustees with
          | [] -> None
          | `Single _ :: ts -> loop ts
          | `Pedersen t :: _ -> Some t.context.threshold
        in
        loop trustees
      in
      let* external_trustees = get_external_trustees metadata in
      let trustees =
        match external_trustees with
        | None -> assert false
        | Some x -> List.mapi (fun i t -> (i + 2, t)) x
      in
      Lwt.return
        ({
           trustees =
             trustees
             |> List.map
                  (fun (index, ({ address; token } : external_trustee)) ->
                    ({
                       address;
                       token;
                       done_ =
                         List.exists
                           (fun (x : _ partial_decryption) ->
                             x.message.owner = index)
                           pds;
                     }
                      : trustee_pd));
           threshold;
         }
          : partial_decryptions)
  | _ -> assert false

let get_shuffles s w (metadata : metadata) =
  let@ shuffle_state cont =
    let* x = Storage.E.get s State in
    match Lopt.get_value x with
    | Some (`Shuffling x) -> cont x
    | _ -> raise @@ Error `NotInExpectedState
  in
  let* shuffles = Public_archive.get_shuffles s w in
  let shuffles = Option.value shuffles ~default:[] in
  let { skipped; token } = shuffle_state in
  let* external_trustees = get_external_trustees metadata in
  let external_trustees =
    match external_trustees with None -> assert false | Some x -> x
  in
  let trustees = None :: List.map (fun x -> Some x) external_trustees in
  Lwt.return
    ({
       shufflers =
         trustees
         |> List.mapi (fun i (trustee : external_trustee option) ->
             let trustee_id = i + 1 in
             let trustee_with_selected =
               match trustee with
               | None -> None
               | Some trustee ->
                   let selected =
                     match token with
                     | None -> false
                     | Some token -> token.trustee = trustee
                   in
                   Some (trustee, selected)
             in
             ({
                trustee = trustee_with_selected;
                fingerprint =
                  List.find_map
                    (fun (h, (o : _ shuffle)) ->
                      if o.message.owner = trustee_id then Some (Some h)
                      else if
                        List.exists
                          (fun x ->
                            match trustee with
                            | Some t when t.address = x -> true
                            | _ -> false)
                          skipped
                      then Some None
                      else None)
                    shuffles;
              }
               : shuffler));
     }
      : shuffles)

let extract_names trustees =
  trustees
  |> List.map (function
    | `Pedersen x ->
        x.verification_keys |> Array.to_list
        |> List.map (fun (x : _ threshold_verification_key) ->
            x.message.message.name)
    | `Single (x : _ basic_parameters) ->
        [ x.verification_key.message.message.name ])
  |> List.flatten
  |> List.mapi (fun i x -> (i + 1, x))

let get_trustee_names s w =
  let* trustees = Public_archive.get_trustees s w in
  match Lopt.get_value trustees with
  | None -> failwith __FUNCTION__
  | Some trustees -> Lwt.return (extract_names trustees)

let get_trustee_by_address s w (metadata : metadata) address =
  let* external_trustees = get_external_trustees metadata in
  match external_trustees with
  | None -> Lwt.return_none
  | Some xs ->
      let rec find = function
        | [] -> Lwt.return_none
        | ((x : external_trustee), (index, name)) :: xs ->
            if x.address = address then Lwt.return_some (x, index, name)
            else find xs
      in
      let* names = get_trustee_names s w in
      find (List.combine xs (List.tl names))

let skip_shuffler s trustee =
  let ok : Belenios_storage_api.shuffle_token option -> _ = function
    | None -> true
    | Some t when t.trustee.address = trustee -> true
    | _ -> false
  in
  let@ x, set = Storage.E.update s State in
  match Lopt.get_value x with
  | Some (`Shuffling { skipped; token })
    when ok token && not (List.mem trustee skipped) ->
      set Value @@ `Shuffling { skipped = trustee :: skipped; token = None }
  | _ -> raise @@ Error `NotInExpectedState

let select_shuffler s w metadata trustee =
  let@ trustee, trustee_id, name =
   fun cont ->
    let* x = get_trustee_by_address s w metadata trustee in
    match x with None -> failwith __FUNCTION__ | Some x -> cont x
  in
  let@ x, set = Storage.E.update s State in
  match Lopt.get_value x with
  | Some (`Shuffling { skipped; _ }) ->
      let t : Belenios_storage_api.shuffle_token =
        { trustee; trustee_id; name = Option.value ~default:"N/A" name }
      in
      set Value @@ `Shuffling { skipped; token = Some t }
  | _ -> raise @@ Error `NotInExpectedState

let post_partial_decryption s (election : Election.t) ~trustee_id
    ~partial_decryption =
  let module W = (val election) in
  let module G = W.G in
  let* pds = Public_archive.get_partial_decryptions s (module W.G) in
  let@ () =
   fun cont ->
    if
      List.exists
        (fun (x : _ partial_decryption) -> x.message.owner = trustee_id)
        pds
    then Lwt.return @@ Stdlib.Error `AlreadyDone
    else cont ()
  in
  let* pks =
    let* trustees = Public_archive.get_trustees s (module W.G) in
    match Lopt.get_value trustees with
    | None -> assert false
    | Some trustees ->
        trustees
        |> List.map (function
          | `Single (x : _ basic_parameters) ->
              [
                ( x.cert.message.verification,
                  x.verification_key.message.message.public_key );
              ]
          | `Pedersen (t : _ threshold_parameters) ->
              List.combine (Array.to_list t.certs)
                (Array.to_list t.verification_keys)
              |> List.map (fun (x, (y : _ threshold_verification_key)) ->
                  (x.message.verification, y.message.message.public_key)))
        |> List.flatten |> Array.of_list |> Lwt.return
  in
  let vk, pvk = pks.(trustee_id - 1) in
  let pd = !*[%desc_of_group: _ partial_decryption] partial_decryption in
  let* et =
    let* x = Public_archive.get_latest_encrypted_tally s in
    match x with
    | None -> assert false
    | Some x -> Lwt.return @@ !*(encrypted_tally_d W.G.t_d) x
  in
  if
    !+[%desc_of_group: _ partial_decryption] pd = partial_decryption
    && pd.message.owner = trustee_id
    && W.E.check_factor et ~vk ~pvk pd
  then
    let* () = Web_persist.add_partial_decryption s partial_decryption in
    Lwt.return @@ Ok ()
  else Lwt.return @@ Stdlib.Error `Invalid

let post_shuffle s (election : Election.t) ~token ~shuffle =
  let@ x, set = Storage.E.update s State in
  match Lopt.get_value x with
  | Some (`Shuffling { skipped; token = Some x }) when token = x.trustee.token
    ->
      Lwt.catch
        (fun () ->
          let module W = (val election) in
          let module G = W.G in
          let shuffle = !*[%desc_of_group: _ shuffle] shuffle in
          let@ vk cont =
            let* trustees = Public_archive.get_trustees s (module W.G) in
            match Lopt.get_value trustees with
            | None -> assert false
            | Some trustees ->
                let keys =
                  trustees
                  |> List.map (function
                    | `Single (t : _ basic_parameters) ->
                        [| t.cert.message.verification |]
                    | `Pedersen (t : _ threshold_parameters) ->
                        t.certs
                        |> Array.map (fun cert -> cert.message.verification))
                  |> Array.concat
                in
                cont @@ keys.(x.trustee_id - 1)
          in
          let* y =
            Web_persist.append_to_shuffles s (module W) x.trustee_id ~vk shuffle
          in
          match y with
          | Some _ ->
              let* () = set Value @@ `Shuffling { skipped; token = None } in
              let* () = Storage.E.del s Audit_cache in
              Lwt.return @@ Ok ()
          | None -> Lwt.return @@ Stdlib.Error `Failure)
        (fun e -> Lwt.return @@ Stdlib.Error (`Invalid e))
  | _ -> Lwt.return @@ Stdlib.Error `Forbidden

let get_records s =
  let@ x, set = Storage.E.update s Records in
  match Lopt.get_value x with
  | Some x -> Lwt.return x
  | None ->
      let* voters = Storage.get_all_voters s in
      let* dynamic = Storage.E.get_dynamic_records s Election All in
      let records =
        voters |> SMap.to_seq
        |> Seq.fold_left
             (fun accu (l, (v : voter)) ->
               let r =
                 match HMap.find_opt (Hash.hash_string l) dynamic with
                 | Some (Some r) -> Some r
                 | _ -> None
               in
               SMap.add v.login r accu)
             SMap.empty
      in
      let* () = set Value records in
      Lwt.return records

let cast_ballot send_confirmation s (election : Election.t) ~ballot ~user
    ~precast_data =
  let { user; name; timestamp } : Web_auth_sig.timestamped_user = user in
  let module W = (val election) in
  let* voter =
    let* x = Web_persist.get_voter s user.name in
    match x with Some x -> Lwt.return x | None -> fail `UnauthorizedVoter
  in
  let weight = Voter.get_weight voter in
  let* show_weight = Web_persist.get_has_explicit_weights s in
  let user_s = user.name in
  let* state = Web_persist.get_election_state s in
  let* voting_open =
    match state with
    | `Open -> Lwt.return_true
    | `Closed -> (
        let* dates = Web_persist.get_election_dates s in
        match (dates.auto_close, dates.grace_period, timestamp) with
        | Some close, Some grace, Some t when t <= close ->
            let now = datetime_now () in
            Lwt.return (Int64.sub now t <= grace)
        | _ -> Lwt.return_false)
    | _ -> Lwt.return_false
  in
  let* () = if not voting_open then fail `ElectionClosed else Lwt.return_unit in
  let* r =
    Web_persist.cast_ballot s ~ballot ~user:user_s ~weight (datetime_now ())
      ~precast_data
  in
  match r with
  | Ok (hash, revote) ->
      let confirmation : confirmation =
        { voter; name; hash; revote; weight = show_weight; email = false }
      in
      let* email = send_confirmation s confirmation in
      let () =
        if revote then
          let uuid = Storage.E.get_uuid s in
          Printf.ksprintf Ocsigen.Messages.accesslog
            "Someone revoted in election %s" (Uuid.to_string uuid)
      in
      Lwt.return { confirmation with email }
  | Error e -> fail e

let state_module = ref None
(* initialized in Web_main *)

let post_acknowledgement s (election : Election.t) ~trustee_id ~acknowledgement
    =
  let module W = (val election) in
  let module G = W.G in
  let* acks = Public_archive.get_acknowledgements s (module G) in
  let@ () =
   fun cont ->
    if
      List.exists
        (fun (_, (x : _ acknowledgement)) -> x.message.owner = trustee_id)
        acks
    then Lwt.return @@ Stdlib.Error `AlreadyDone
    else cont ()
  in
  let* trustees = Public_archive.get_trustees s (module G) in
  let@ trustees =
    Option.unwrap (Lwt.fail Not_found) (Lopt.get_value trustees)
  in
  let vk, _, _ = (trustee_keys trustees).(trustee_id - 1) in
  match !*[%desc_of_group: _ acknowledgement] acknowledgement with
  | ack
    when !+[%desc_of_group: _ acknowledgement] ack = acknowledgement
         && ack.message.owner = trustee_id
         && W.E.check_acknowledgement ~vk ack ->
      let* () = Web_persist.add_acknowledgement s acknowledgement in
      Lwt.return @@ Ok ()
  | _ | (exception _) -> Lwt.return @@ Stdlib.Error `Invalid

let handle_trustee ~token method_ body s (metadata : metadata)
    (election : Election.t) =
  let module W = (val election) in
  let module G = W.G in
  let* state = Web_persist.get_election_state s in
  match state with
  | `Open | `Closed -> (
      (* the tally has not started yet: acknowledgements are allowed *)
      let@ trustee_id = with_trustee token metadata in
      let@ () = handle_generic_error in
      match method_ with
      | `GET ->
          let* acks = Public_archive.get_acknowledgements s (module G) in
          let status =
            if
              List.exists
                (fun (_, (x : _ acknowledgement)) ->
                  x.message.owner = trustee_id)
                acks
            then `Acknowledged
            else `Acknowledge
          in
          return_json `OK (!+[%desc_of_group: _ election_trustee_status] status)
      | `POST -> (
          let@ acknowledgement = body.run Fun.id in
          let* x =
            post_acknowledgement s (module W) ~trustee_id ~acknowledgement
          in
          match x with
          | Ok () -> ok
          | Error `AlreadyDone -> conflict
          | Error `Invalid -> bad_request)
      | _ -> method_not_allowed)
  | `EncryptedTally -> (
      match method_ with
      | `GET ->
          let@ trustee_id = with_trustee token metadata in
          let@ () = handle_generic_error in
          let* private_key =
            find_trustee_private_key metadata trustee_id (module G)
          in
          return_json `OK
            (!+[%desc_of_group: _ election_trustee_status] (`Tally private_key))
      | `POST -> (
          let@ trustee_id = with_trustee token metadata in
          let@ () = handle_generic_error in
          let@ partial_decryption = body.run Fun.id in
          let* x =
            post_partial_decryption s (module W) ~trustee_id ~partial_decryption
          in
          match x with
          | Ok () -> ok
          | Error `AlreadyDone -> conflict
          | Error `Invalid -> bad_request)
      | _ -> method_not_allowed)
  | `Shuffling -> (
      match method_ with
      | `GET ->
          return_json `OK
            (!+[%desc_of_group: _ election_trustee_status] `Shuffle)
      | `POST -> (
          let@ token = Option.unwrap unauthorized token.token in
          let@ () = handle_generic_error in
          let@ shuffle = body.run Fun.id in
          let* election = Public_archive.get_election s in
          let@ election = Option.unwrap not_found (Lopt.get_value election) in
          let* x = post_shuffle s election ~token ~shuffle in
          match x with
          | Ok () -> ok
          | Error `Forbidden -> forbidden
          | Error _ -> bad_request)
      | _ -> method_not_allowed)
  | _ -> precondition_failed

let handle_logo ~token method_ body s (metadata : metadata) =
  let set_logo logo =
    match metadata.sealed with
    | Some true -> forbidden
    | _ ->
        let@ x, set = Storage.E.update s Metadata in
        let* () =
          match Lopt.get_value x with
          | Some x -> set Value { x with logo }
          | None -> assert false
        in
        ok
  in
  match method_ with
  | `GET ->
      let@ () = handle_generic_error in
      let@ logo cont =
        match metadata.logo with None -> not_found | Some x -> cont x
      in
      let@ content cont =
        match Base64.decode logo with
        | Ok x -> cont (String x)
        | Error _ -> not_found
      in
      return_generic { mime = "image/png"; content }
  | `PUT ->
      let@ _ = with_administrator token metadata in
      let@ () = handle_generic_error in
      let@ logo = body.run Fun.id in
      if String.length logo <= !Web_config.max_election_logo_size_kb * 1024 then
        match Base64.encode logo with
        | Ok x -> set_logo (Some x)
        | Error _ -> bad_request
      else request_entity_too_large
  | `DELETE ->
      let@ _ = with_administrator token metadata in
      let@ () = handle_generic_error in
      set_logo None
  | _ -> method_not_allowed

let dispatch_election ~token endpoint method_ body s (election : Election.t)
    (metadata : metadata) =
  let module W = (val election) in
  let module G = W.G in
  match endpoint with
  | [ "audit-cache" ] -> (
      match method_ with
      | `GET ->
          let* x = Web_persist.get_audit_cache s in
          let@ x = Option.unwrap not_found x in
          return_json `OK @@ !+audit_cache_d x
      | _ -> method_not_allowed)
  | [ "sealing-log" ] -> (
      let@ _ = with_administrator token metadata in
      match method_ with
      | `GET -> (
          let* x = Storage.E.get s Sealing_log in
          match Lopt.get_string x with
          | Some content ->
              return_generic { mime = "text/plain"; content = String content }
          | None -> not_found)
      | _ -> method_not_allowed)
  | [ "voters" ] -> (
      let@ _ = with_administrator token metadata in
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          let* x = Storage.get_all_voters s in
          return_json `OK (!+voters_d x)
      | _ -> method_not_allowed)
  | [ "records" ] -> (
      let@ _ = with_administrator token metadata in
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          let* x = get_records s in
          return_json `OK (!+election_records_d x)
      | _ -> method_not_allowed)
  | [ "partial-decryptions" ] -> (
      match method_ with
      | `GET ->
          let@ _ = with_administrator token metadata in
          let@ () = handle_generic_error in
          let* x = get_partial_decryptions s (module W.G) metadata in
          return_json `OK (!+partial_decryptions_d x)
      | _ -> method_not_allowed)
  | [ "nh-ciphertexts" ] -> (
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          Lwt.catch
            (fun () ->
              let* x = Public_archive.get_nh_ciphertexts s in
              return_json `OK x)
            (function Election_not_found _ -> not_found | e -> Lwt.reraise e)
      | _ -> method_not_allowed)
  | [ "encrypted-tally" ] -> (
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          Lwt.catch
            (fun () ->
              let* x = Public_archive.get_latest_encrypted_tally s in
              match x with None -> not_found | Some x -> return_json `OK x)
            (function Election_not_found _ -> not_found | e -> Lwt.reraise e)
      | _ -> method_not_allowed)
  | [ "shuffles" ] -> (
      match method_ with
      | `GET ->
          let@ _ = with_administrator token metadata in
          let@ () = handle_generic_error in
          let* x = get_shuffles s (module W.G) metadata in
          return_json `OK (!+shuffles_d x)
      | _ -> method_not_allowed)
  | [ "shuffles"; shuffler ] -> (
      match method_ with
      | `POST -> (
          let@ _ = with_administrator token metadata in
          let@ request = body.run !*shuffler_request_d in
          let@ () = handle_generic_error in
          match request with
          | `Skip ->
              let* () = skip_shuffler s shuffler in
              ok
          | `Select ->
              let* () = select_shuffler s (module W.G) metadata shuffler in
              ok)
      | _ -> method_not_allowed)
  | [ "ballots" ] -> (
      match method_ with
      | `GET -> (
          let@ () = handle_generic_error in
          let* x = Storage.E.get s Ballots_info in
          match Lopt.get_string x with
          | None -> not_found
          | Some x -> return_json `OK x)
      | `POST ->
          let@ () = handle_generic_error in
          let@ state_module cont =
            match !state_module with
            | None -> failwith "anomaly: state_module not initialized"
            | Some x -> cont x
          in
          let module State = (val state_module : Web_auth_sig.STATE) in
          let@ ballot = body.run Fun.id in
          let@ precast_data cont =
            Lwt.try_bind
              (fun () -> Web_persist.precast_ballot s ~ballot)
              (function
                | Ok x -> cont x | Error e -> raise @@ Error (`CastError e))
              (function
                | Election_not_found _ -> not_found | e -> Lwt.reraise e)
          in
          let lang =
            let sp = Eliom.Common.get_sp () in
            let@ lang =
              Option.bind
                (Ocsigen.Request.header sp.sp_request.request_info
                   (Ocsigen_http.Header.Name.of_string "Accept-Language"))
            in
            Language.of_string_opt lang
          in
          let* state = State.create_election s { lang; ballot; precast_data } in
          let json =
            match state with
            | None -> `Assoc []
            | Some state -> `Assoc [ ("state", `String state) ]
          in
          return_json `Unauthorized (Json.to_string json)
      | _ -> method_not_allowed)
  | [ "ballots"; prefix ] -> (
      let@ prefix cont =
        match prefix with "all" -> cont All | p -> cont (Prefix p)
      in
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          let* x = Storage.E.get_dynamic_records s Ballot prefix in
          x |> Desc.Json.to_json ballot_dynamic_records_d |> return_yojson `OK
      | _ -> method_not_allowed)
  | [ "objects"; hash ] -> (
      match method_ with
      | `GET -> (
          let@ () = handle_generic_error in
          let* x = Public_archive.get_data s (Hash.of_hex hash) in
          match x with Some x -> return_json `OK x | None -> not_found)
      | _ -> method_not_allowed)
  | [ "archive-header" ] -> (
      match method_ with
      | `GET -> (
          let@ () = handle_generic_error in
          let* x = Storage.E.get s Dates in
          match Lopt.get_value x with
          | Some { finalization = Some timestamp; _ } ->
              Archive.make_header ~timestamp
              |> Desc.Json.to_json Archive.header_d
              |> return_yojson `OK
          | _ -> not_found)
      | _ -> method_not_allowed)
  | [ "last-event" ] -> (
      match method_ with
      | `GET -> (
          let@ () = handle_generic_error in
          let* x = Storage.E.get s Last_event in
          match Lopt.get_string x with
          | Some x -> return_json `OK x
          | None -> not_found)
      | _ -> method_not_allowed)
  | [ "roots" ] -> (
      match method_ with
      | `GET ->
          let@ () = handle_generic_error in
          let* x = Public_archive.get_roots s in
          return_json `OK (!+roots_d x)
      | _ -> method_not_allowed)
  | [ "archive.zip" ] -> (
      match method_ with
      | `GET -> (
          let@ _ = with_administrator token metadata in
          let* x = Storage.E.get_confidential_archive s in
          match x with
          | Some x ->
              return_generic { mime = "application/zip"; content = Stream x }
          | None -> not_found)
      | _ -> method_not_allowed)
  | _ -> not_found

let dispatch ~token ~ifmatch endpoint method_ body =
  match endpoint with
  | [] -> (
      let@ account, _ = Option.unwrap unauthorized (get_account_user token) in
      let get () =
        let* elections = Storage.get_elections_by_owner account.id in
        Lwt.return @@ Desc.Json.to_json summary_list_d elections
      in
      match method_ with
      | `GET -> handle_get get
      | `POST -> (
          let@ () = handle_ifmatch ifmatch get in
          let@ draft = body.run !*draft_d in
          let@ () = handle_generic_error in
          let* uuid = Api_drafts.post_drafts account draft in
          match uuid with
          | Some uuid -> return_json `OK (!+uuid_d uuid)
          | None -> forbidden)
      | _ -> method_not_allowed)
  | [ uuid ] -> (
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let@ metadata cont =
        let* x = Storage.E.get s Metadata in
        match Lopt.get_value x with Some x -> cont x | None -> assert false
      in
      let get () =
        let* x = get_election_status s in
        Lwt.return @@ Desc.Json.to_json election_status_d x
      in
      let@ () = handle_generic_error in
      match method_ with
      | `GET -> handle_get get
      | `POST -> (
          let@ () = handle_ifmatch ifmatch get in
          let@ _ = with_administrator token metadata in
          let@ request = body.run !*admin_request_d in
          match request with
          | (`Open | `Close) as x ->
              let@ () =
               fun cont ->
                if metadata.sealed = Some true then forbidden else cont ()
              in
              let doit =
                match x with
                | `Open -> Web_persist.open_election
                | `Close -> Web_persist.close_election
              in
              let* b = doit s in
              if b then ok else forbidden
          | (`ComputeEncryptedTally | `FinishShuffling) as x ->
              let@ () = handle_generic_error in
              let doit =
                match x with
                | `ComputeEncryptedTally -> Web_persist.compute_encrypted_tally
                | `FinishShuffling -> Web_persist.finish_shuffling
              in
              let* b = doit s in
              if b then ok else forbidden
          | `ReleaseTally ->
              let@ () = handle_generic_error in
              let* () = Web_persist.release_tally s in
              ok
          | `Archive ->
              let@ () = handle_generic_error in
              let* () = Storage.E.archive_election s in
              ok
          | `Seal seal ->
              let@ () = handle_generic_error in
              let* () = Web_persist.seal_election s seal in
              ok)
      | `DELETE ->
          let@ _ = with_administrator token metadata in
          let* () = Storage.E.delete_election s in
          ok
      | _ -> method_not_allowed)
  | [ uuid; "election" ] -> (
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let* election = Public_archive.get_election s in
      match Lopt.get_string election with
      | Some election -> (
          match method_ with
          | `GET -> return_json `OK election
          | _ -> method_not_allowed)
      | None -> (
          let* se = Storage.E.get s Draft in
          match Lopt.get_value se with
          | None -> not_found
          | Some se -> (
              let get () =
                let (W (_, Draft (v, se))) = se in
                let { version; group; _ } : _ raw_draft_election = se in
                let module G = (val Group.make { version; group }) in
                let public_key = G.to_string G.g in
                Election.make_raw_election ~version
                  (Template (v, se.questions))
                  ~uuid ~group ~public_key
                |> Lwt.return
              in
              match method_ with
              | `GET -> handle_get get
              | _ -> method_not_allowed)))
  | [ uuid; "trustees" ] -> (
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      match method_ with
      | `GET ->
          Lwt.try_bind
            (fun () ->
              let* election = Public_archive.get_election s in
              let election = Option.get @@ Lopt.get_value election in
              let module W = (val election) in
              let* trustees = Public_archive.get_trustees s (module W.G) in
              Lwt.return @@ Option.get @@ Lopt.get_string trustees)
            (fun raw -> return_json `OK raw)
            (fun _ ->
              let* se = Storage.E.get s Draft in
              match Lopt.get_value se with
              | None -> not_found
              | Some (W (w, _)) ->
                  let module G = (val w) in
                  let@ metadata cont =
                    let* x = Storage.E.get s Metadata in
                    match Lopt.get_value x with
                    | None -> assert false
                    | Some x -> cont x
                  in
                  let@ trustees_uuid cont =
                    match metadata.trustees with
                    | None -> precondition_failed
                    | Some x -> cont x
                  in
                  let@ trustees cont =
                    let@ s = Storage.T.with_transaction trustees_uuid in
                    let* trustees = Storage.T.get s (Trustees G.spec) in
                    match Lopt.get_value trustees with
                    | Some trustees -> cont trustees
                    | None -> (
                        let* trustees =
                          Storage.T.get s (Trustees_draft G.spec)
                        in
                        match Lopt.get_value trustees with
                        | None -> assert false
                        | Some trustees -> (
                            match trustees.mode with
                            | `Basic x -> (
                                let ts = x.trustees in
                                try
                                  cont
                                  @@ List.map
                                       (fun (x : _ draft_basic_trustee) ->
                                         match x.parameters with
                                         | None -> raise Exit
                                         | Some x -> `Single x)
                                       ts
                                with Exit -> precondition_failed)
                            | `Threshold x -> (
                                match x.parameters with
                                | None -> precondition_failed
                                | Some tp -> cont [ `Pedersen tp ])))
                  in
                  trustees |> !+[%desc_of_group: _ trustees] |> return_json `OK)
      | _ -> method_not_allowed)
  | [ uuid; "automatic-dates" ] -> (
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let get () =
        let* x = Web_persist.get_election_automatic_dates s in
        Lwt.return @@ Desc.Json.to_json election_auto_dates_d x
      in
      match method_ with
      | `GET -> handle_get get
      | `PUT ->
          let@ metadata cont =
            let* x = Storage.E.get s Metadata in
            match Lopt.get_value x with
            | Some x -> cont x
            | None -> assert false
          in
          let@ _ = with_administrator token metadata in
          let@ () =
           fun cont ->
            if metadata.sealed = Some true then forbidden else cont ()
          in
          let@ () = handle_ifmatch ifmatch get in
          let@ d = body.run !*election_auto_dates_d in
          let@ () = handle_generic_error in
          let* () = Web_persist.set_election_automatic_dates s d in
          ok
      | _ -> method_not_allowed)
  | uuid :: "draft" :: endpoint ->
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let@ se, set = Storage.E.update s Draft in
      let@ se = Option.unwrap not_found (Lopt.get_value se) in
      let@ metadata cont =
        let@ x, set = Storage.E.update s Metadata in
        match Lopt.get_value x with
        | Some x -> cont (x, fun x -> set Value x)
        | None -> assert false
      in
      let set ?(billing = false) x =
        let* () =
          let metadata, set_metadata = metadata in
          match (billing, metadata.billing_request) with
          | true, _ | _, None -> Lwt.return_unit
          | false, Some id ->
              let* () = set_metadata { metadata with billing_request = None } in
              Billing.remove ~id
        in
        set Value x
      in
      Api_drafts.dispatch_draft ~token ~ifmatch endpoint method_ body s uuid
        (se, set) metadata
  | [ uuid; "trustee" ] -> (
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let* election = Public_archive.get_election s in
      match Lopt.get_value election with
      | None -> not_found
      | Some election ->
          let@ metadata cont =
            let* x = Storage.E.get s Metadata in
            match Lopt.get_value x with
            | None -> assert false
            | Some x -> cont x
          in
          handle_trustee ~token method_ body s metadata election)
  | [ uuid; "logo" ] ->
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let* metadata = Web_persist.get_election_metadata s in
      handle_logo ~token method_ body s metadata
  | uuid :: endpoint ->
      let@ uuid = Option.unwrap bad_request (Option.wrap Uuid.of_string uuid) in
      let@ s = Storage.E.with_transaction uuid in
      let* election = Public_archive.get_election s in
      let@ election = Option.unwrap not_found @@ Lopt.get_value election in
      let* metadata = Web_persist.get_election_metadata s in
      dispatch_election ~token endpoint method_ body s election metadata
