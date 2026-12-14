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

type t = { levels : int list list; not_ranked : int list }
type place = Level of int | Not_ranked

let create ~levels n =
  { levels = List.init levels (fun _ -> []); not_ranked = List.init n Fun.id }

let insert ?before candidate xs =
  let rec loop = function
    | [] -> [ candidate ]
    | x :: _ as xs when Some x = before -> candidate :: xs
    | x :: xs -> x :: loop xs
  in
  loop xs

let check_level i t =
  if i < 0 || i >= List.length t.levels then
    Printf.ksprintf invalid_arg "there is no level %d" i

let move ?before candidate place t =
  if before = Some candidate then t
  else
    let remove = List.filter (fun x -> x <> candidate) in
    let levels = List.map remove t.levels in
    let not_ranked = remove t.not_ranked in
    match place with
    | Not_ranked -> { levels; not_ranked = insert ?before candidate not_ranked }
    | Level i ->
        check_level i t;
        let f j xs = if i = j then insert ?before candidate xs else xs in
        { levels = List.mapi f levels; not_ranked }

let insert_level i t =
  let before = List.filteri (fun j _ -> j < i) t.levels in
  let after = List.filteri (fun j _ -> j >= i) t.levels in
  { t with levels = before @ ([] :: after) }

let delete_level i t =
  check_level i t;
  match List.nth t.levels i with
  | [] -> Some { t with levels = List.filteri (fun j _ -> j <> i) t.levels }
  | _ -> None

let make_ranks t levels =
  let n = List.(length (concat (t.not_ranked :: t.levels))) in
  let ranks = Array.make n 0 in
  List.iteri (fun i xs -> List.iter (fun x -> ranks.(x) <- i + 1) xs) levels;
  ranks

let ranks_of_levels t = make_ranks t (List.filter (( <> ) []) t.levels)

let ranks_of_positions t =
  make_ranks t (List.map (fun x -> [ x ]) (List.concat t.levels))

let of_ranks ranks =
  let get_candidates rank =
    List.init (Array.length ranks) Fun.id
    |> List.filter (fun i -> ranks.(i) = rank)
  in
  let max_rank = Array.fold_left max 0 ranks in
  {
    levels = List.init max_rank (fun i -> get_candidates (i + 1));
    not_ranked = get_candidates 0;
  }
