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

(** Questions as seen by voters, and their answers. This does not depend on any
    user interface. *)

open Belenios

type question =
  | Select of Question.Homomorphic.question
  | Lists of Question.Lists.question
  | Majority_judgment of
      Question.Non_homomorphic.question * Question.Non_homomorphic.mj_extra
  | Schulze of
      Question.Non_homomorphic.question * Question.Non_homomorphic.schulze_extra
  | Stv of
      Question.Non_homomorphic.question * Question.Non_homomorphic.stv_extra
  | Numbers of Question.Non_homomorphic.question
      (** Without any counting method: a number must be given to each answer. *)

val parse_question : Question.t -> question
(** Raises [Failure] if the question is not supported. *)

val get_title : question -> string

(** {2 Checking answers} *)

type t = int shape
(** The answer to a question, in the format expected by cryptographic
    primitives. *)

type problem =
  | Blank_and_other
  | Too_few of { min : int }
  | Too_many of { max : int }
  | Missing_grade of { candidate : int }
  | Invalid_number

type issue = { problem : problem; candidates : int list }
(** [candidates] are the indexes of the candidates to highlight. The blank vote
    comes after all candidates. *)

type result = (t, issue list) Stdlib.result

val select : Question.Homomorphic.question -> blank:bool -> bool array -> result

val lists : bool array array -> result
(** The first element of each list tells whether the list itself is selected. *)

val majority_judgment : blank:bool -> int option array -> result
(** Takes the index of the grade of each candidate. *)

val preferential : blank:bool -> int array -> result
(** Takes the rank of each candidate (see {!Ranking}). *)

val numbers : int option array -> result

(** {2 Reading answers} *)

val is_blank : t -> bool
(** Whether the answer to a [Majority_judgment], [Schulze] or [Stv] question is
    a blank vote. *)
