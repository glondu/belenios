(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2020-2025 Inria                                           *)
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

open GettextTypes
module StringMap = Map.Make (String)

let check_format_compatibility str1 str2 =
  let open CamlinternalFormatBasics in
  let open CamlinternalFormat in
  let (Fmt_EBB fmt1) = fmt_ebb_of_string str1 in
  ignore (format_of_string_format str2 (Format (fmt1, str1)))

let build_string_map mo =
  let map, _ =
    GettextMo.fold_mo Ignore
      (fun translation accu ->
        match translation with
        | Singular (str_id, str) ->
            if String.contains str_id '%' then
              check_format_compatibility str_id str;
            StringMap.add str_id (str, None) accu
        | Plural (str_id, _, _) ->
            Printf.ksprintf failwith "unsupported: Plural(%S, _, _)" str_id)
      StringMap.empty mo
  in
  map

let () =
  build_string_map Sys.argv.(1)
  |> StringMap.bindings
  |> List.map (fun (str_id, (str, plural)) ->
      match plural with
      | None -> (str_id, `List [ `String str ])
      | Some lst ->
          ( str_id,
            `List [ `String str; `List (List.map (fun x -> `String x) lst) ] ))
  |> (fun x -> `Assoc x)
  |> Yojson.Safe.to_channel stdout
