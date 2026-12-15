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

open Belenios

(** {1 Input and output} *)

val printl1 : string Lwt.t -> unit Lwt.t
val printl2 : (string * string) Lwt.t -> unit Lwt.t
val lines_of_stdin : unit -> string list Lwt.t
val chars_of_stdin : unit -> string Lwt.t
val lines_of_file : Lwt_io.file_name -> string list Lwt.t

val string_of_file : Lwt_io.file_name -> string Lwt.t
(** Without leading and trailing whitespace *)

val load_from_file : (string -> 'a) -> Lwt_io.file_name -> 'a list option Lwt.t
(** Parses each line of the file, if it exists *)

val find_bel_in_dir : ?uuid:Uuid.t -> string -> string Lwt.t
(** The name of the .bel file of the election [uuid], or of the single .bel file
    in the directory *)

(** {1 Downloading elections} *)

val download_archive : (string -> Lwt_unix.file_descr -> unit Lwt.t) ref
(** Set in [Tool_archive_pull] *)

val download : string -> string -> Uuid.t -> string option Lwt.t
(** [download dir url uuid] downloads the archive of election [uuid] from the
    server at [url] into [dir], and returns its file name. *)

(** {1 Command line} *)

val failcmd : ('a, unit, string, 'b) format4 -> 'a
(** Reports an error in the command line, see [wrap_main] *)

val get_mandatory_opt : string -> 'a option -> 'a
val key_value_list_of_json : Json.t -> (string * string) list

val wrap_main :
  (unit -> unit Lwt.t) -> [> `Error of bool * string | `Ok of unit ]

val common_man : Cmdliner.Manpage.block list

module type CMDLINER_MODULE = sig
  val cmd : unit Cmdliner.Cmd.t
end

val dir_t : string Cmdliner.Term.t
val optdir_t : string option Cmdliner.Term.t
val uuid_t : string option Cmdliner.Term.t
val url_t : string option Cmdliner.Term.t
val key_t : string option Cmdliner.Term.t
val default_version : int
