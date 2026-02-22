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

open CommonOptions
open Options

let soulseek_ini = create_options_file "soulseek.ini"
let soulseek_section = file_section soulseek_ini ["Soulseek"] "Soulseek options"
  
  
let max_connected_servers = define_option soulseek_section
  ["max_connected_servers"] 
    "The number of servers you want to stay connected to" int_option 10

(* let ip_cache_timeout = define_option soulseek_section
    ["ip_cache_timeout"]
    "The time an ip address can be kept in the cache"
    float_option 3600. *)

let load_serverlist = define_option soulseek_section ["load_serverlist"]
  "Download a list of servers"
    bool_option true
  
(*
let main_server_name = define_option soulseek_section ["main_server_name"]
    "The main server to connect to" string_option "mail.soulseek.org"

let main_server_port = define_option soulseek_section ["main_server_port"]
  "The main server to connect to" int_option 2242
*)
  
let slsk_port = define_option soulseek_section ["client_port"]
  ~restart: true
  "The port to bind the client to"
    port_option 2234
  
let login = define_option soulseek_section ["login"]
  "Your login on SoulSeek" string_option ""

let password = define_option soulseek_section ["password"]
    "Your password on SoulSeek" string_option "mldonkey"
  
let max_known_servers = define_option soulseek_section
    ["query_serverlist_limit"] 
  "The limit on the number of servers to avoid asking for a new list" int_option 100
  

let verbose_clients = 
  define_option soulseek_section ["verbose_clients"] 
  "level of verbosity when communicating with clients" 
    int_option 0
    
let verbose_servers = 
  define_option soulseek_section ["verbose_servers"] 
    "level of verbosity when communicating with servers" int_option 0

let next_token = 
  (* Should be 32b int, actually *)
  define_option soulseek_section ["next_token"]
    "the last token used for a query is saved here" int_option 1

let options_version = define_option soulseek_section ["options_version"]
    ~internal: true
    "(internal option)"
    int_option 0

let shortname o =
  Printf.sprintf "SLSK-%s" (shortname o)

let average_upload_speed = 
  define_option soulseek_section ["average_upload_speed"] 
  "average upload speed in kbps"
  (* Starting point could be 10% of mobile upload speed as of 2025 *)
  int64_option 1000L

let client_write_timeout =
  define_option soulseek_section ["client_write_timeout"]
  "The maximum time in seconds we wait to continue pushing data to client in uploading"
  int_option 60

(* TODO runtime _changes_ of this value
   should be detected and communicated to server/s *)
let status_on_slsk_net =
  define_option soulseek_section ["status_on_slsk_net"]
  "Online status in soulseek network - 0=Offline, 1=Away, 2=Online"
  int_option 0 

let gui_soulseek_options_panel = 
  (*
  define_option soulseek_section ["gui_soulseek_options_panel"]
  "Which options are configurable in the GUI option panel, and in the
  soulseek section. Last entry indicates the kind of widget used (B=Boolean,T=Text)"
(list_option (tuple3_option (string_option, string_option, string_option)))
  *)
  [
    "Port", shortname slsk_port, "T";
(*
    "Main Server Name", shortname main_server_name, "T";
    "Main Server Port", shortname main_server_port, "T";
  *)
    "Login (nothing for global one)", shortname login, "T";
    "Password", shortname password, "T";
    "Status", shortname status_on_slsk_net, "T";
  ]

let mask_msg =
  define_option soulseek_section ["mask_msg"]
  "Enable masking of known often repeated messages - e.g. server login greetings in console"
  bool_option true
 
let message_len_max =
  define_option soulseek_section ["message_len_max"]
  "Maximum message length received in a P connection"
  int_option 469762048 (* 448 MiB, taken from Nicotine+ *)
 
let max_create_room_per_server =
  define_option soulseek_section ["max_create_room_per_server"]
  "Maximum number of rooms to create from the ones reported by the server ordered from more to less users"
  int_option 1000

let userinfo_description = define_option soulseek_section ["userinfo_description"]
  "Description sent to respond UserInfoRequest messages from peers"
  string_option ""

let userinfo_upload_permitted =
  define_option soulseek_section ["userinfo_upload_permitted"]
  "Upload permitted policy sent to respond UserInfoRequest messages from peers. Values: 0 NoOne, 1 EveryOne. Not used values: 2 listed only, 3 permitted only"
  int_option 1

let userinfo_pic_b64 = define_option soulseek_section ["userinfo_pic_b64"]
  "Base64 encoded picture; sent to respond UserInfoRequest messages from peers"
  string_option "iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAYAAAAf8/9hAAAABmJLR0QA/wD/AP+gvaeTAAAACXBIWXMAAAsSAAALEgHS3X78AAAAB3RJTUUH0gkSFTgRA+AXcwAAAipJREFUeAHVUk1oE1EQ/jab3U2T1PysqbW1sW1Ck9oaIooiXoqehPTo0Z+r9FQkuWgOOQn2KFahQTyWXhTBeqiCQhUj2KixP2kqFNPGgEsTkrRJdrP73F1NiNK7OPDmzcyb+ebnDfDfE7VfB1euXr4T7EO4sbMMhRCI3ECW4k9MRaPRu3/7000DISRYLBaC7l7X/EgfPb6ZT6NmtuBHuYG9eslGSbWLps6e/lAoVE8kEtZYLJbXYqlwJPJmcfXlMc7CWPpP9zBgCCADwnYB/lMeEIXg08Iq3CcPa+5QagSbH3KSWJF2z/kvrFBqZtPo6HF7NHbz9pOHt655ezuwmCVwjh0CzzthO2CDIivIz29h2CUh9bWEkbPjk4/nns4ml5aKrRn4fEOX7k+45whtxkxORtcwr2YkYBkWBgOFrbd53AgY8OL9N0SmkwGKolJaC0aNaZROr8NhHcTOHsHyuwzWvmwA6oSMRhqciYWnoxtG1q42oZNf5X8C+Hw+FCoNOK2AycXAe8YNhmH07Bxngnm9DKVeVGvSae3XBRiaQiqVyrz+XNTVwNEh2O12HOR5OB1OdFqt6vBK+ltZcWSa5WuGFgDLsh8FeB9URQXdtQLEugjVETRNoyHKGOBYbAt15GXPlI70m7UANP1efPb6wkZXZjf3HclnK5AkST/Pp19h0H0ECcH/KB6Pz7QDtH6h3ahtopE1hEsWAdVKFWPe89maRPbdxPa4fyP/BHt4zGn1nuf8AAAAAElFTkSuQmCC"

