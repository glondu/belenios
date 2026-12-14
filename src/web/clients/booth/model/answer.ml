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

open Belenios
open Question

type question =
  | Select of Homomorphic.question
  | Lists of Lists.question
  | Majority_judgment of Non_homomorphic.question * Non_homomorphic.mj_extra
  | Schulze of Non_homomorphic.question * Non_homomorphic.schulze_extra
  | Stv of Non_homomorphic.question * Non_homomorphic.stv_extra
  | Numbers of Non_homomorphic.question

let parse_question (Q q : Question.t) =
  let module X = (val q.type_) in
  match X.Id with
  | Homomorphic.Id -> Select q.value
  | Lists.Id -> Lists q.value
  | Non_homomorphic.Id -> (
      match (Non_homomorphic.get_counting_method q.extra, q.extra) with
      | `MajorityJudgment x, _ -> Majority_judgment (q.value, x)
      | `Schulze x, _ -> Schulze (q.value, x)
      | `STV x, _ -> Stv (q.value, x)
      | `None, Some (`Assoc o)
        when List.mem_assoc "type" o || List.mem_assoc "method" o ->
          failwith "unsupported counting method"
      | `None, _ -> Numbers q.value)
  | _ -> failwith "unsupported question type"

let get_title = function
  | Select { question; _ }
  | Lists { question; _ }
  | Majority_judgment ({ question; _ }, _)
  | Schulze ({ question; _ }, _)
  | Stv ({ question; _ }, _)
  | Numbers { question; _ } ->
      question

type t = int shape

type problem =
  | Blank_and_other
  | Too_few of { min : int }
  | Too_many of { max : int }
  | Missing_grade of { candidate : int }
  | Invalid_number

type issue = { problem : problem; candidates : int list }
type result = (t, issue list) Stdlib.result

let make f xs = Shape.Array (Array.map (fun x -> Shape.Atomic (f x)) xs)
let of_bool x = if x then 1 else 0

(* Indexes of the elements that satisfy a predicate *)
let find_indexes f xs =
  Array.to_seqi xs
  |> Seq.filter_map (fun (i, x) -> if f x then Some i else None)
  |> List.of_seq

let error problem candidates = Error [ { problem; candidates } ]

let select (q : Homomorphic.question) ~blank checked =
  let selected = find_indexes Fun.id checked in
  let n = List.length selected in
  if blank && n > 0 then
    error Blank_and_other (selected @ [ Array.length checked ])
  else if (not blank) && n < q.min then error (Too_few { min = q.min }) []
  else if (not blank) && n > q.max then
    error (Too_many { max = q.max }) selected
  else
    (* the blank vote, if it is allowed, comes first *)
    let blank = if q.blank then [| blank |] else [||] in
    Ok (make of_bool (Array.append blank checked))

let lists checked =
  let has_candidate xs = xs.(0) && List.length (find_indexes Fun.id xs) > 1 in
  if Array.exists has_candidate checked then
    Ok (Shape.Array (Array.map (make of_bool) checked))
  else error (Too_few { min = 1 }) []

let make_blank xs = Ok (make (fun _ -> 0) xs)

let majority_judgment ~blank grades =
  if blank then make_blank grades
  else
    match find_indexes Option.is_none grades with
    | [] ->
        (* grades start at 1 in ballots *)
        Ok (make (function None -> 0 | Some i -> i + 1) grades)
    | missing ->
        let f i =
          { problem = Missing_grade { candidate = i }; candidates = [ i ] }
        in
        Error (List.map f missing)

let preferential ~blank ranks =
  if blank then make_blank ranks else Ok (make Fun.id ranks)

let numbers xs =
  let is_invalid = function None -> true | Some x -> x < 0 in
  match find_indexes is_invalid xs with
  | [] -> Ok (make (Option.value ~default:0) xs)
  | invalid -> error Invalid_number invalid

let is_blank answer = Array.for_all (( = ) 0) (Shape.to_array answer)
