(* Copyright 2001, 2002 b8_bavard, b8_fee_carabine, INRIA *)
(*
    This file is part of mldonkey.

    mldonkey is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    mldonkey is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with mldonkey; if not, write to the Free Software
    Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
*)

open Printf2
open Options
open CommonTypes
open CommonOptions
open CommonServer

open SlskTypes
open SlskOptions
open SlskGlobals
 
let old_files = 
  define_option soulseek_section ["old_files"]
  "" (list_option (tuple2_option (string_option, int64_option))) []

let servers = 
  define_option soulseek_section ["servers"]
  "List of 4-tuple elements, each containing \"nickname\", \"either IP or resolvable host name\", port and \"comment\"  to a Soulseek server. E.g. [(\"slsknet\", \"server.slsknet.org\", 2242, \"official soulseek servers vip name\"); ...]. Note: once loaded from this config file, each server is also registered in servers config file"
  (list_option (tuple4_option (string_option, string_option, int_option, string_option)))
  [ ("slsknet","server.slsknet.org", 2242, "official soulseek servers vip name"); ]

let server_to_value h =
  (* Below, servers.ini h.server_addr contains an Ip.addr,
     that is to say an Ip.AddrIp or an Ip.AddrName;
     the addr_to_value takes whatever it finds
     and converts to an string and from there to a value;
     so, server_addr can be e.g. "example.com" but also "1.1.1.1" *)
  let list = [
    "server_name", string_to_value h.server_name;
    "server_addr", Ip.addr_to_value h.server_addr;
    "server_port", int_to_value h.server_port;
    "server_info", string_to_value h.server_info;
    (*"server_nusers", int_to_value (Int64.to_int h.server_nusers);*)
    ] in
    list

let value_to_server assocs =
  let get_value name conv = conv (List.assoc name assocs) in
  (*let get_value_nil name conv =
  try conv (List.assoc name assocs) with _ -> []
  in *)
  let server_addr = get_value "server_addr" Ip.value_to_addr in
  let server_port = get_value "server_port" value_to_int in
  let t = Ip.ip_of_addr server_addr in (* DNS *)
  if (Ip.valid t) && (server_port>0) && (server_port<65536) then begin
    let h = new_server server_addr server_port in
    let ip =
      (Ip.string_of_addr server_addr)
      and port = server_port
      and file = (options_file_name servers_ini)
    in
    (try
       h.server_name <- get_value "server_name" value_to_string
     with _ -> 
       lprintf_nl "Error loading server_name for %s:%d from %s."
                   ip port file
    );
    (try
       h.server_info <- get_value "server_info" value_to_string
     with _ -> 
       lprintf_nl "Error loading server_info for %s:%d from %s."
                   ip port file 
    );
    as_server h.server_server
  end else failwith "Bad Server DNS"

let load _ =
  if !verbose then lprintf_nl "Loading %s." (options_file_name soulseek_ini);
  (try
     Options.load soulseek_ini;
  with Sys_error _ ->
     Options.save_with_help soulseek_ini;
  );
  config_files_loaded := true;
  if !verbose then lprintf_nl "Done loading %s."
                               (options_file_name soulseek_ini)
  

let save _ =
  if !config_files_loaded then begin
    (* Below block makes any server value in use
       not present in soulseek.ini servers to be added to it;
       at this point we have no interactive add server command for slsk
       (in the 'n' style for donkey or 'dcn' for dc)
       so any new server would come from servers.ini for now.
    *)
    servers =:= List.map (fun s ->
      let host = Ip.string_of_addr s.server_addr in
      let port = s.server_port in
      let name = s.server_name in
      let info = s.server_info in
      (name, host, port, info)
    ) (Hashtbl2.to_list SlskGlobals.servers_by_addr);
    Options.save_with_help soulseek_ini;
  end

let _ =
  network.op_network_server_of_option <- value_to_server;
  server_ops.op_server_to_option      <- server_to_value;

  network.op_network_load_complex_options <- load;
  network.op_network_save_complex_options <- save;
