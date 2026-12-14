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

(** Rankings of candidates, as edited by voters in preferential voting. They do
    not depend on any user interface.

    Candidates are designated by their index in the question. They are spread
    over a sequence of levels, followed by the candidates which are not ranked.
    The candidates of a level are ordered: this is irrelevant when equality is
    accepted, and is the actual ranking otherwise (there is then a single
    level). *)

type t = private { levels : int list list; not_ranked : int list }
type place = Level of int | Not_ranked

val create : levels:int -> int -> t
(** [create ~levels n] has [levels] empty levels, and [n] candidates which are
    not ranked. *)

val move : ?before:int -> int -> place -> t -> t
(** [move ?before candidate place ranking] puts [candidate] just before another
    candidate of [place], or at the end by default. *)

val insert_level : int -> t -> t
(** [insert_level i ranking] adds an empty level, that becomes the [i]-th one.
*)

val delete_level : int -> t -> t option
(** Returns [None] if the level is not empty. *)

(** {2 Conversion to ranks}

    There is a rank for each candidate, starting from 1 for the most preferred
    one. 0 means that the candidate is not ranked. *)

val ranks_of_levels : t -> int array
(** Candidates of the same level have the same rank. Empty levels are ignored.
*)

val ranks_of_positions : t -> int array
(** Candidates all have different ranks. *)

val of_ranks : int array -> t
(** Inverse of [ranks_of_levels], except that empty levels are lost, as well as
    the order of candidates in each level. *)
