(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2021-2026 Inria                                           *)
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

let () =
  Eliom.Service.register_eliom_module "belenios" Belenios_server.Web_main.main

let () =
  let alt_msg =
    "Alternate config file (default " ^ Ocsigen.Config.get_config_file () ^ ")"
  and silent_msg = "Silent mode (error messages in errors.log only)"
  and pid_msg = "Specify a file where to write the PIDs of servers"
  and daemon_msg = "Daemon mode (detach the process)"
  and verbose_msg = "Verbose mode"
  and debug_msg = "Extremely verbose mode (debug)"
  and version_msg = "Display version number and exit" in
  try
    Arg.parse_argv Sys.argv
      [
        ("-c", Arg.String Ocsigen.Config.set_configfile, alt_msg);
        ("--config", Arg.String Ocsigen.Config.set_configfile, alt_msg);
        ("-s", Arg.Unit Ocsigen.Config.set_silent, silent_msg);
        ("--silent", Arg.Unit Ocsigen.Config.set_silent, silent_msg);
        ("-p", Arg.String Ocsigen.Config.set_pidfile, pid_msg);
        ("--pidfile", Arg.String Ocsigen.Config.set_pidfile, pid_msg);
        ("-v", Arg.Unit Ocsigen.Config.set_verbose, verbose_msg);
        ("--verbose", Arg.Unit Ocsigen.Config.set_verbose, verbose_msg);
        ("--debug", Arg.Unit Ocsigen.Config.set_debug, debug_msg);
        ("-d", Arg.Unit Ocsigen.Config.set_daemon, daemon_msg);
        ("--daemon", Arg.Unit Ocsigen.Config.set_daemon, daemon_msg);
        ("--version", Arg.Unit Ocsigen.Config.display_version, version_msg);
      ]
      (fun _ -> ())
      "usage: belenios-server [-c configfile]"
  with Arg.Help s ->
    print_endline s;
    exit 0

let () = Ocsigen.Server.exec (Ocsigen.Parseconfig.parse_config ())
