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
open Booth_model

let check name b = if not b then Printf.ksprintf failwith "%s failed" name

(* Rankings *)

let () =
  let check name (t : Ranking.t) levels not_ranked =
    check name (t.levels = levels && t.not_ranked = not_ranked)
  in
  let open Ranking in
  let r = create ~levels:2 3 in
  check "create" r [ []; [] ] [ 0; 1; 2 ];
  let r = r |> move 2 (Level 1) |> move 0 (Level 1) in
  check "move to a level" r [ []; [ 2; 0 ] ] [ 1 ];
  check "move to the same level" (move 2 (Level 1) r) [ []; [ 0; 2 ] ] [ 1 ];
  check "move back" (move 2 Not_ranked r) [ []; [ 0 ] ] [ 1; 2 ];
  check "move before" (move ~before:2 1 (Level 1) r) [ []; [ 1; 2; 0 ] ] [];
  check "move before, backwards"
    (move ~before:2 0 (Level 1) r)
    [ []; [ 0; 2 ] ]
    [ 1 ];
  check "move before itself"
    (move ~before:2 2 (Level 1) r)
    r.levels r.not_ranked;
  check "insert first" (insert_level 0 r) [ []; []; [ 2; 0 ] ] [ 1 ];
  check "insert last" (insert_level 2 r) [ []; [ 2; 0 ]; [] ] [ 1 ];
  let () =
    match delete_level 0 r with
    | Some r -> check "delete" r [ [ 2; 0 ] ] [ 1 ]
    | None -> failwith "delete failed"
  in
  assert (delete_level 1 r = None);
  (* empty levels do not matter *)
  assert (ranks_of_levels r = [| 1; 0; 1 |]);
  assert (ranks_of_levels (move 1 (Level 0) r) = [| 2; 1; 2 |]);
  assert (ranks_of_positions r = [| 2; 0; 1 |]);
  assert (ranks_of_positions (create ~levels:1 2) = [| 0; 0 |]);
  let ranks = [| 2; 0; 1; 2 |] in
  check "of ranks" (of_ranks ranks) [ [ 2 ]; [ 0; 3 ] ] [ 1 ];
  assert (ranks_of_levels (of_ranks ranks) = ranks);
  check "of blank ranks" (of_ranks [| 0; 0 |]) [] [ 0; 1 ]

(* Answers *)

let is expected = function
  | Ok x -> !+Json.t_d (Desc.Json.to_json (shape_d Desc.Core.int) x) = expected
  | Error _ -> false

let refused problem candidates = function
  | Ok _ -> false
  | Error xs -> xs = [ { Answer.problem; candidates } ]

let () =
  let q blank min max : Question.Homomorphic.question =
    { answers = [| "a"; "b"; "c" |]; blank; min; max; question = "q" }
  in
  let select ?(blank = false) q xs = Answer.select q ~blank xs in
  check "select" (select (q false 1 2) [| true; false; true |] |> is "[1,0,1]");
  check "select, blank allowed"
    (select (q true 1 2) [| true; false; true |] |> is "[0,1,0,1]");
  check "select, blank"
    (select ~blank:true (q true 1 2) [| false; false; false |] |> is "[1,0,0,0]");
  check "select, blank and other"
    (select ~blank:true (q true 1 2) [| false; true; false |]
    |> refused Blank_and_other [ 1; 3 ]);
  check "select, too few"
    (select (q true 1 2) [| false; false; false |]
    |> refused (Too_few { min = 1 }) []);
  check "select, too many"
    (select (q true 1 2) [| true; true; true |]
    |> refused (Too_many { max = 2 }) [ 0; 1; 2 ]);
  check "select, nothing"
    (select (q false 0 1) [| false; false; false |] |> is "[0,0,0]")

let () =
  let open Answer in
  check "lists"
    (lists [| [| false; false |]; [| true; true; false |] |]
    |> is "[[0,0],[1,1,0]]");
  check "no list"
    (lists [| [| false; false |]; [| false; false; false |] |]
    |> refused (Too_few { min = 1 }) []);
  check "list without candidates"
    (lists [| [| false; false |]; [| true; false; false |] |]
    |> refused (Too_few { min = 1 }) []);
  check "grades"
    (majority_judgment ~blank:false [| Some 0; Some 2 |] |> is "[1,3]");
  check "missing grades"
    (majority_judgment ~blank:false [| None; Some 2; None |]
    = Error
        [
          { problem = Missing_grade { candidate = 0 }; candidates = [ 0 ] };
          { problem = Missing_grade { candidate = 2 }; candidates = [ 2 ] };
        ]);
  check "blank grades"
    (majority_judgment ~blank:true [| None; Some 2 |] |> is "[0,0]");
  check "ranks" (preferential ~blank:false [| 2; 0; 1 |] |> is "[2,0,1]");
  check "blank ranks" (preferential ~blank:true [| 2; 0; 1 |] |> is "[0,0,0]");
  check "numbers" (numbers [| Some 0; Some 42 |] |> is "[0,42]");
  check "invalid numbers"
    (numbers [| Some 0; Some (-1); None |] |> refused Invalid_number [ 1; 2 ])

(* Questions *)

let () =
  let parse x = Answer.parse_question (!*Question.t_d x) in
  let nh extra =
    Printf.sprintf
      {|{"type":"NonHomomorphic","value":{"answers":["a"],"question":"q"}%s}|}
      extra
  in
  let () =
    match
      parse
        (nh
           {|,"extra":{"type":"PreferentialVoting","method":"STV","blank":true,"seats":1}|})
    with
    | Stv (_, { blank = true; seats = 1 }) -> ()
    | _ -> failwith "stv"
  in
  let () =
    match parse (nh "") with Numbers _ -> () | _ -> failwith "numbers"
  in
  match
    parse (nh {|,"extra":{"type":"PreferentialVoting","method":"Foo"}|})
  with
  | exception Failure _ -> ()
  | _ -> failwith "unsupported"
