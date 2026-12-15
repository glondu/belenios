(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2020-2023 Inria                                           *)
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

(* For each source string that has no translation, copy msgid as translation *)
(* Usage: ocaml fill_en_po.ml < en.po | sponge en.po *)

#use "topfind";;
#require "re";;

let rex = Re.Pcre.regexp "^msgid (.*)$"

let rec process_msgid ic oc =
  match input_line ic with
  | exception End_of_file -> ()
  | line ->
     match Re.Pcre.exec ~rex line with
     | s -> process_msgstr (Re.Pcre.get_substring s 1) ic oc
     | exception Not_found ->
        Printf.fprintf oc "%s\n%!" line;
        process_msgid ic oc

and process_msgstr msgid ic oc =
  match input_line ic with
  | exception End_of_file -> failwith "unexpected eof"
  | line ->
     if line = "msgstr \"\"" then
       process_empty msgid ic oc
     else (
       Printf.fprintf oc "msgid %s\n%s\n%!" msgid line;
       process_msgid ic oc
     )

and process_empty msgid ic oc =
  match input_line ic with
  | exception End_of_file ->
     Printf.fprintf oc "msgid %s\nmsgstr %s\n%!" msgid msgid;
  | line ->
     if line = "" then (
       Printf.fprintf oc "msgid %s\nmsgstr %s\n\n%!" msgid msgid;
       process_msgid ic oc
     ) else (
       Printf.fprintf oc "msgid %s\nmsgstr \"\"\n%s\n" msgid line;
       process_msgid ic oc
     )

let () = process_msgid stdin stdout
