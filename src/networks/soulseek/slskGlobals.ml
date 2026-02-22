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
open CommonInteractive
open Md4
open Int64ops
open CommonOptions
open CommonResult
open BasicSocket
open CommonGlobals
open CommonTypes
open CommonClient
open CommonComplexOptions
open GuiProto
open Options
open CommonFile
open CommonUser
open CommonRoom
open CommonTypes
open CommonShared
open CommonUploads
open CommonServer
open CommonSwarming
open SlskOptions
open SlskTypes
open TcpBufferedSocket

open CommonNetwork

let empty_string = ""

let log_prefix = "[SLSK]"

let lprintf_nl ?exn fmt =
  lprintf_nl2 ?exn log_prefix fmt


(* Below, *_to_string methods related to SlskTypes *)
let peer_sock_state_to_str ps = match ps with
    | NoConnection -> "NoConnection" 
    | ConnectionWaiting ctoken -> "ConnectionWaiting"
    | Connection sock -> "Connection"

let p_init_state_to_str st_opt = match st_opt with
    | None -> "None"
    | Some st ->
      (match st with
      | MeSentPeerInit             t -> Printf.sprintf "MeSentPeerInit(%d)"      t
      | MeSentConnectToPeerWaiting t -> Printf.sprintf "MeSentConnectToPeerWaiting(%d)" t
      | MeSentConnectToPeer        t -> Printf.sprintf "MeSentConnectToPeer(%d)" t
      | MeRecvPeerInit             t -> Printf.sprintf "MeRecvPeerInit(%d)"      t
      | MeRecvConnectToPeer        t -> Printf.sprintf "MeRecvConnectToPeer(%d)" t
      )

let init_msgs_id_to_str c =
    (match c.client_init_msgs_id with
    | None -> "undef"
    | Some ((id_name,id_idx), is_peer_init_trying, is_conn_to_peer_trying) ->
      Printf.sprintf "%s(%s,%d)"
        (match (is_peer_init_trying, is_conn_to_peer_trying) with
        | (true,true)   -> "PeerInit+CnToPeer"
        | (true,false)  -> "CnToPeer"
        | (false,true)  -> "PeerInit"
        (* Would be buggy, since by then None should be set as msg_id,
           except when PeerInit received *)
        | (false,false) -> "done"
        )
        id_name id_idx
    )

let slsk_upload_state_to_str st = match st with
    | UploadIdle                 -> Printf.sprintf "UploadIdle"
    | UploadsQueued              -> Printf.sprintf "UploadsQueued"
    | UploadWaiting  (t, sh, peer_sh_name, time) ->
      Printf.sprintf "UploadWaiting (%d token, \"%s\", \"%s\", %f time)"
                      t sh.shared_codedname peer_sh_name time
    | UploadAccepted (t, sh, peer_sh_name)       ->
      Printf.sprintf "UploadAccepted (%d token, \"%s\", \"%s\")"
                      t sh.shared_codedname peer_sh_name
    | Uploading      (t, sh, peer_sh_name, sock) ->
      Printf.sprintf "Uploading (%d token, \"%s\", \"%s\", %s:%d sock)"
                      t
                      sh.shared_codedname
                      peer_sh_name
                      (Ip.to_string (peer_ip sock))
                      (peer_port sock)

let tx_rej_reason_to_str t =
     match t with
     | Banned           -> "Banned"
     | Cancelled        -> "Cancelled"
     | Complete         -> "Complete"
     | FileNotShared    -> "File not shared." 
     | FileReadError    -> "File read error."
     | PendingShutdown  -> "Pending shutdown."
     | Queued           -> "Queued"
     | TooManyFiles     -> "Too many files" 
     | TooManyMegabytes -> "Too many megabytes"
     | Unknown s        -> Printf.sprintf "Unknown: %s." s

let tx_rej_reason_to_type s =
     match (String.lowercase s) with
     | "Banned"             -> Banned
     | "Cancelled"          -> Cancelled
     | "Complete"           -> Complete
     | "File not shared."   -> FileNotShared
     | "File read error."   -> FileReadError
     | "Pending shutdown."  -> PendingShutdown
     | "Queued"             -> Queued
     | "Too many files"     -> TooManyFiles
     | "Too many megabytes" -> TooManyMegabytes
     | s                    -> Unknown s

let slsk_async_task_type_to_str task = match task with
    (* Each one has an id and an optional func;
       the id plus None func is used in select etc,
       while id plus Some func is used to set *)
    | Dummy (dummy_id, _ ) ->
      Printf.sprintf "Dummy %s" dummy_id
    | PeerInitAfterPeerAddrResolv ( client_name , _ ) ->
      Printf.sprintf "PeerInitAfterPeerAddrResolv: client_name=%s" client_name
    | ClientSendMsgsAfterConnectToPeer ( client_name, _ ) ->
      Printf.sprintf "ClientSendMsgsAfterConnectToPeer: client_name=%s" client_name
    | UploadAfterPReconnect ( (client_name, token), _ ) ->
      Printf.sprintf "UploadAfterPReconnect: client_name=%s, token=%d" client_name token
    | _ -> Printf.sprintf "<Unkown>"
  (*| SearchResultReplyAfterPeerAddrResolv (string * (x -> y -> z )) *)

let time_diff_to_str now_epoch tout_epoch =
    let tout_ahead = (tout_epoch -. now_epoch) > 0. in
    let diff = if tout_ahead
      then Unix.localtime (tout_epoch -. now_epoch)
      else Unix.localtime (now_epoch  -. tout_epoch)
    in
    let years,months,days,hours,minutes,seconds =
        diff.tm_year - 70,
        diff.tm_mon  -  0,
        diff.tm_yday -  0,
        diff.tm_hour -  1,
        diff.tm_min  -  0,
        diff.tm_sec  -  0
    in
    Printf.sprintf "%s%s%s%s %s%s%s"
      (if tout_ahead then "+" else "-")
      (if years <> 0 then Printf.sprintf "%dy" years else "")
      (if months <> 0 then Printf.sprintf "%dmo" months else "")
      (if days <> 0 then Printf.sprintf "%dd" days else "")
      (if hours <> 0 then Printf.sprintf "%dh" hours else "")
      (if minutes <> 0 then Printf.sprintf "%dm" minutes else "")
      (if seconds <> 0 then Printf.sprintf "%ds" seconds else "0s")
    (*e.g.
      {Unix.tm_sec = 24; tm_min = 46; tm_hour = 22; tm_mday = 20;
      tm_mon = 9; tm_year = 125; tm_wday = 1; tm_yday = 292; tm_isdst = true}
    *)
(* end of *_to_string methods related to SlskTypes *)


let slsk_async_task_type_and_tout_to_str task =
    Printf.sprintf "%s, timeout=%f (%s)"
    (slsk_async_task_type_to_str task.task)
    task.timeout
    (time_diff_to_str (Unix.gettimeofday ()) task.timeout)


let slasher str =
  (* convert path slashes to the local preferred ones *)
  match Filename.dir_sep with
  | "\\" -> String.map (fun c -> if c = '/' then '\\' else c) str
  | "/"  -> String.map (fun c -> if c = '\\' then '/' else c) str
  

let client_async_tasks_period = 1.
let progress_ul_period = 2.

(*  E.g. for p connecting a peer directly *)
let get_peer_address_response_reception_timeout = 5.
(*  E.g. for p connecting a peer indirectly *)
let connect_to_peer_response_reception_timeout = 6.
(*  E.g. implies one of the above succeeding *)
let before_f_p_reconnect_timeout = 6.
(*  E.g. receiving the TransferOkReply from peer *)
let transfer_request_response_reception_timeout = 20.  
(*  E.g. receiving the PeerPierceFirewall F from peer *)
let transfer_reply_ok_response_reception_timeout = 10.

let max_len_queued_init_msgs = 25
 
let network = new_network "SLSK" "Soulseek"  
    [ 
    NetworkHasServers; 
    NetworkHasSearch;
    NetworkHasUpload;
    NetworkHasRooms;
    NetworkHasChat;
  ]
  
let connection_manager = network.network_connection_manager      
  
  (*
let (result_ops : result CommonResult.result_ops) = 
  CommonResult.new_result_ops network
    *)

let (server_ops : server CommonServer.server_ops) = 
  CommonServer.new_server_ops network

let (room_ops : room CommonRoom.room_ops) = 
  CommonRoom.new_room_ops network
  
let (user_ops : user CommonUser.user_ops) = 
  CommonUser.new_user_ops network
  
let (file_ops : file CommonFile.file_ops) = 
  CommonFile.new_file_ops network
  
let (client_ops : client CommonClient.client_ops) = 
  CommonClient.new_client_ops network

let config_files_loaded = ref false

let listen_sock = ref (None : TcpServerSocket.t option)

let local_login () = 
  if !!login = "" then !!CommonOptions.global_login else !!login

let client_state client =
  CommonClient.client_state (CommonClient.as_client client.client_client)

let ip_port_from_sock sock =
  let ip, ip_ok =
    try (Ip.to_string (TcpBufferedSocket.peer_ip sock)), true
    with e -> Printf.sprintf "<ip unknown: %s>" (Printexc2.to_string e), false
  in
  let port, port_ok =
    try Printf.sprintf "%d" (TcpBufferedSocket.peer_port sock), true
    with e -> Printf.sprintf "<port unknown: %s>" (Printexc2.to_string e), false
  in
  ip, port, ip_ok, port_ok
  
let mask_msg_times : (string * float) list ref = ref []
let can_mask_msg id duration_secs =
  let timeout = (float_of_int (duration_secs)) +. (BasicSocket.current_time ()) in
  let add id =
    mask_msg_times := !mask_msg_times @ [(id, timeout)];
  in
  match List.assoc_opt id !mask_msg_times with
  | None ->
    add id;
    false
  | Some timestamp ->
    if timestamp > BasicSocket.current_time ()
    then true
    else begin
      mask_msg_times := List.remove_assoc id !mask_msg_times;
      add id;
      false
    end
let reset_mask_msg id =
  mask_msg_times := List.remove_assoc id !mask_msg_times


(*  Servername, phrases *)
let servers_excluded_search_phrases : (string * string list) list ref = ref []

let add_excluded_search_phrases (servername:string) (phrases:string list) =
  List.remove_assoc servername !servers_excluded_search_phrases;
  servers_excluded_search_phrases := !servers_excluded_search_phrases @ [(servername, phrases)]

let check_excluded_search_phrases servername phrase =
  List.find_opt (fun server_phrase ->
    server_phrase = phrase
  ) (List.assoc servername !servers_excluded_search_phrases) 


let set_server_state s state =
  set_server_state (as_server s.server_server) state
let set_client_state s state =
  set_client_state (as_client s.client_client) state
let set_room_state s state =
  set_room_state (as_room s.room_room) state
let server_num s = server_num (as_server s.server_server)
let file_num s = file_num (as_file s.file_file)
let server_state s = server_state (as_server s.server_server)
let file_state s = file_state (as_file s.file_file)
let server_must_update s = server_must_update (as_server s.server_server)
let file_must_update s = file_must_update (as_file s.file_file)
let user_num  u = user_num  (as_user u.user_user)
  
let file_size file = file.file_file.impl_file_size
let file_downloaded file = file_downloaded (as_file file.file_file)
let file_age file = file.file_file.impl_file_age
let file_fd file = file_fd (as_file file.file_file)
  
let file_orig_filepath_from_client client_name file =
    let orig_filepath = ref "" in
    List.iter (fun (c_name,stored_orig_filepath) ->
        if c_name = client_name then orig_filepath := stored_orig_filepath
    ) file.file_assocs_client_orig_filepath;
    !orig_filepath

let client_type c =
  client_type (as_client c.client_client)

let nknown_servers = ref 0
let connected_servers = ref ([] : server list)

let servers_by_addr = Hashtbl.create 13
  
let new_server addr port =
  try
    Hashtbl.find servers_by_addr (addr, port) 
  with _ ->
      incr nknown_servers;
      let rec h = { 
          server_server = server_impl;
          server_name = "<unknown>";
          server_addr = addr;
          server_nusers = Int64.zero;
          server_nuserspriv = Int64.zero;
          server_nrooms = Int64.zero;
          server_info = "";
          server_connection_control = new_connection_control ();
          server_sock = NoConnection;
          server_port = port;
          server_nick = 0;
          server_last_nick = "";
          server_search = None;
          server_search_timeout = 0.0;
          server_users = [];
        } and 
        server_impl = {
          dummy_server_impl with
          impl_server_val = h;
          impl_server_ops = server_ops;
        }       in
      server_add server_impl;
      Hashtbl.add servers_by_addr (addr, port) h;
      h

let searches = ref ([] :  (int * CommonTypes.search) list)

let clients_by_name = (Hashtbl.create 113 : (string, SlskTypes.client) Hashtbl.t)

let users_by_name = Hashtbl.create 114

let results_by_file :
    (string * string * int64, CommonResult.StoredResult.stored_result)
    Hashtbl.t = Hashtbl.create 111

let new_user name =
  try
    Hashtbl.find users_by_name name
  with _ ->
      let rec user = {
          user_nick = name;
          user_user = user_impl;
          user_rooms = [];
        } and user_impl = {
          dummy_user_impl with
          impl_user_ops = user_ops;
          impl_user_val = user;
        }
      in
      Hashtbl.add users_by_name name user;
      user_add user_impl;
      user      

let check_client_country_code c =
  if Geoip.active () then
    match c.client_country_code with
    | None ->
        (match c.client_addr with
        | Some (ip,port) ->
            c.client_country_code <- Geoip.get_country_code_option ip
        | _ -> ())
    | _ -> ()


(* Four rate funcs taken from src/networks/bittorrent/bTRate.ml *)
let rate_new () =
   let t = Int64.of_int (last_time ()) in
   {
     ratesince = t -- 1L;
     lasttime = t;
     rate = Int64.zero;
   }

let rate_get rate : Int64.t =
   rate.rate

let rate_update ?(amount=Int64.zero) rate  =
   let t = Int64.of_int (last_time ()) in
     (try 
       rate.rate <- (rate.rate ** (rate.lasttime -- rate.ratesince) ++ amount)
                    // (t -- rate.ratesince)
     with Division_by_zero ->
       rate.rate <- Int64.zero
     );
     rate.lasttime <- t;
     (* this controls the softening interval in the rate formula
        reaches up to 20s max                                 *)
     if rate.ratesince < (t -- 20L) then
       rate.ratesince <- (t -- 20L)

let rate_update_no_change rate =
   (* reset: this forces rate_update to reflect next cycle rate only,
      without the effect of the previously calculated rate
      over the softening interval;
      at the same time it does that without resetting current rate value
      to 0, so old value is available until new, instant one, is known *)
   let t = Int64.of_int (last_time ()) in
     rate.ratesince <- t;
     rate.lasttime <- t

(*  Clients with async tasks waiting to be served or expired *)
let clients_async_tasking : (string*client) list ref = ref []
let add_to_clients_async_tasking c =
    match ( 
      List.find_opt (fun (_,c_iter) ->
        c_iter.client_name = c.client_name
      ) !clients_async_tasking 
    ) with
    | None ->
      if !verbose_msg_clients
      then lprintf_nl "Added client to clients_async_tasking queue(n=%d). Client=%s"
           ((List.length !clients_async_tasking)+1) c.client_name;
      (* TODO set a max list size? *)
      clients_async_tasking := !clients_async_tasking @ [(c.client_name,c)];
      c.client_async_tasks_enabler := true
    | _ -> ()

let dummy_async_task =
    { timeout=0.;
      retry=0;
      task=Dummy ("", Some (fun () ->() ));
      args_id=None;
    }

let check_empty_async_tasks c =
    (List.length c.client_async_tasks) = 0

let task_at_head_timedout tasks =
    (* Prerrequisite: caller should check tasks is not empty;
       I use clock in basicSocket.ml instead of Unix.gettimeofday ()*)
    (List.hd tasks).timeout <= BasicSocket.current_time ()

let task_pattern_gen task_type =
    (* a task pattern is a task that only needs
       to have filled the id specifically,
       rest doesn't matter *)
    match task_type with
    | Dummy _ -> dummy_async_task
    | PeerInitAfterPeerAddrResolv (id, _) ->
      { dummy_async_task with task = PeerInitAfterPeerAddrResolv ( id, None) }
    | ClientSendMsgsAfterConnectToPeer (id, _) ->
      { dummy_async_task with task = ClientSendMsgsAfterConnectToPeer (id, None) }
    | UploadAfterPReconnect (id, _) ->
      { dummy_async_task with task = UploadAfterPReconnect (id, None) }

let tasks_equal_id task other_task =
    (match task.task with
    | PeerInitAfterPeerAddrResolv (id, _) ->
      (match other_task.task with
      | PeerInitAfterPeerAddrResolv (other_id, _) ->
        if id = other_id then true else false
      | _ -> false
      )
    | ClientSendMsgsAfterConnectToPeer (id, _) ->
      (match other_task.task with
      | ClientSendMsgsAfterConnectToPeer (other_id, _) ->
        id = other_id
      | _ -> false
      )
    | UploadAfterPReconnect ((id1,id2), _) ->
      (match other_task.task with
      | UploadAfterPReconnect ((other_id1,other_id2), _) ->
        if id1 = other_id1 && id2 = other_id2 then true else false
      | _ -> false
      )
    | _ -> 
      if !verbose_msg_clients || !verbose_msg_servers
      then lprintf_nl "%s: no async task type matched \"%s\"" __FUNCTION__ (slsk_async_task_type_to_str task.task);
      false
    )

let task_present c task_pattern =
    List.find_opt (fun task ->
          tasks_equal_id task task_pattern
    ) c.client_async_tasks

let remove_async_task c task_to_remove =
    let rec remove tasks task accum =
        match tasks with
        | [] -> accum
        | task :: rest_tasks ->
          if tasks_equal_id task task_to_remove
          then remove rest_tasks task accum
          else remove rest_tasks task (task :: accum)
    in
    c.client_async_tasks <- remove c.client_async_tasks task_to_remove [];
    if check_empty_async_tasks c then begin
       clients_async_tasking :=
         List.remove_assoc c.client_name !clients_async_tasking;
       c.client_async_tasks_enabler := false
    end
 
let add_async_task c task_type timeout retry args_id =
    (* Note that this raises ExitWithTask <task>
       if a task with same id is already there *)
    let task_gen task_type timeout retry =
        let task =
          match task_type with
           | Dummy _ -> dummy_async_task
           | PeerInitAfterPeerAddrResolv (id, Some f) ->
             {timeout=timeout ;
              retry=retry     ;
              task=PeerInitAfterPeerAddrResolv (id, Some f);
              args_id=args_id ;}
           | ClientSendMsgsAfterConnectToPeer (id, Some f) ->
             {timeout=timeout ;
              retry=retry     ;
              task=ClientSendMsgsAfterConnectToPeer (id, Some f);
              args_id=args_id ;}
           | UploadAfterPReconnect (id, Some f) ->
             {timeout=timeout ;
              retry=retry     ;
              task=UploadAfterPReconnect (id, Some f);
              args_id=args_id ;}
        in
        task
    in
    (* TODO set a max list size?, e.g. 1000 *)
    let final_add_async_task c task =
        match task_present c task with
        | Some task -> raise (ExitWithTask task)
        | None      -> 
          let compare_tasks_by_timeout t1 t2 =
              compare t1.timeout t2.timeout
          in
          c.client_async_tasks <-
            List.sort compare_tasks_by_timeout (c.client_async_tasks @ [task]);
          if not (check_empty_async_tasks c) then begin
            add_to_clients_async_tasking c
          end
    in
    let task = task_gen task_type timeout retry
    in
    if !verbose_connect || !verbose_upload
    then lprintf_nl "Adding async task by id. Client=\"%s\", task_type=\"%s\""
                     c.client_name (slsk_async_task_type_and_tout_to_str task);
    final_add_async_task c task

let consume_async_task_by_id c task_type =
    let task_pattern = task_pattern_gen task_type
    in
    (match task_present c task_pattern with
    | None ->
      if !verbose_connect || !verbose_upload then
      lprintf_nl "Task not found anywhere in queue by using task_type=\"%s\": ignoring consume async call. Client=\"%s\""
                 (slsk_async_task_type_to_str task_type) c.client_name
    | Some task ->
      if !verbose_connect || !verbose_upload then
         lprintf_nl "Consuming async task by id. Client=\"%s\", task=\"%s\""
                     c.client_name (slsk_async_task_type_and_tout_to_str task);
      (try
          match task.task with
          | Dummy                                _            -> ()
          | PeerInitAfterPeerAddrResolv          (id, Some f) -> f task
          | ClientSendMsgsAfterConnectToPeer     (id, Some f) -> f task
          | UploadAfterPReconnect                (id, Some f) -> f task
      with e ->
        lprintf_nl "Exception while consuming async task. Task=\"%s\" reason=\"%s\""
                (slsk_async_task_type_to_str task_type) (Printexc2.to_string e);
        remove_async_task c task;
        if check_empty_async_tasks c then begin
          c.client_async_tasks_enabler := false
        end;
        raise e
      );
      remove_async_task c task;
      if check_empty_async_tasks c then begin
         clients_async_tasking :=
           List.remove_assoc c.client_name !clients_async_tasking;
         c.client_async_tasks_enabler := false
      end
    )

let remove_async_task_by_id c task_type =
    let task_pattern = task_pattern_gen task_type
    in
    match task_present c task_pattern with
    | None -> ()
    | Some task ->
      if !verbose_connect || !verbose_upload
      then lprintf_nl "Removing async task by id. Client=\"%s\", task=\"%s\""
                   c.client_name (slsk_async_task_type_and_tout_to_str task);
      remove_async_task c task

let async_tasks_handler () =
    (* Before adding a task to the list, check there is no one with same variant constructor and id
       - if no one, then add task keeping time order, enable timer, and continue
       - if one already there, just continue

       Sometimes the code after an event will inspect the list and
       find and run a task reactively to an event, removing it after run.

       Other tasks will be run reactively to timer timeout events,
       in a fifo bases; the task handler (this) will:
       - check if list emtpy or head list not timedout yet
         - if any of those, leave (disabling first the timer if emtpy list)
         - if not, take list, run headtask, assign rest of the list and recurse
    *)
    let rec process c async_tasks =
        (match async_tasks with
        | [] ->
          c.client_async_tasks <- [];
          c.client_async_tasks_enabler := false
        | task :: rest_tasks ->
          let head_timedout =
            try
              task_at_head_timedout [task]
            with Failure _ -> false
          in
          if head_timedout then begin
            if !verbose_connect || !verbose_upload then
               lprintf_nl "Timedout oldest async task in queue(n=%d), consuming it. Client=\"%s\", task_type=\"%s\""
                          (List.length async_tasks)
                          c.client_name
                          (slsk_async_task_type_and_tout_to_str task);
            (* note: if a task should not be run after timeout,
               the logic for that should be in the f function,
               that can inspect task.timeout value *)
            (try
               (match task.task with
               | PeerInitAfterPeerAddrResolv          (id, Some f) ->
                 f task
               | ClientSendMsgsAfterConnectToPeer     (id, Some f) ->
                 f task
               | UploadAfterPReconnect                (id, Some f) ->
                 f task
               )
             with e ->
               lprintf_nl "Error: timer consumed async task excepted. Client=\"%s\", task=\"%s\", reason=\"%s\""
                           c.client_name
                           (slsk_async_task_type_to_str task.task)
                           (Printexc2.to_string e)
            );
            c.client_async_tasks <- rest_tasks;
            process c rest_tasks
          end
        )
    in
    let rec proc_clients_async_tasking lst next_lst =
      match lst with
      | [] ->
        clients_async_tasking := next_lst
      | (name, c) :: rest_lst ->
        process c c.client_async_tasks;
        if !(c.client_async_tasks_enabler)
        then proc_clients_async_tasking rest_lst (next_lst @ [(name,c)])
        else proc_clients_async_tasking rest_lst next_lst
    in
    proc_clients_async_tasking !clients_async_tasking []


(* let new_client name = ...

   I moved this definition to slskClients.ml looking
   for simpler dependencies management
*)




let clients_username client =
  let name = client.client_user.user_nick in
  name

let reset_servers_trying_init c =
  c.client_nservers_trying_init <- (0,0)
let incr_servers_trying_init c =
  match c.client_nservers_trying_init with
   (working,total) -> c.client_nservers_trying_init <- (working+1,total+1);
   total +1
let cancel_one_server_trying_init c =
  match c.client_nservers_trying_init with
   (working,total) -> c.client_nservers_trying_init <- (working-1,total);
   working -1
  

let result_sources = Hashtbl.create 1000
  
let add_result_source r (s : user) (index : string) =
  let ss = 
    try
      Hashtbl.find result_sources r.stored_result_num
    with _ ->
        let ss = ref [] in
        Hashtbl.add result_sources r.stored_result_num ss;
        ss
  in
  let key = (s, index) in
  if not (List.mem key !ss) then begin
      ss := key :: !ss
    end
      
let new_result client_name filename filesize =
  let key = (client_name, filename, filesize) in
  try
    Hashtbl.find results_by_file key
  with _ ->
      let rec r = {
          (* Dummy_result, from commonResult.ml, does not define a username,
             ip or port field so we can not indicate in the gui
             from who the request come from (if any, a comment field) *)
          dummy_result with
          result_names = [filename];
          result_size = filesize;
        (*result_tags = []; TODO add support for this?. result_comment? *)
          (* Unless given as a tag, this would be enough for now: *)
          result_format = CommonSearch.result_format_of_name filename;
          (* Unless given as a tag, this would be enough for now: *)
          result_type = CommonSearch.result_media_of_name filename;
          result_source_network = network.network_num;
        } in
      let rs = update_result_num r in
      Hashtbl.add results_by_file key rs;
      rs
            
let rooms_by_name = Hashtbl.create 13
  
let new_room name =
  try 
    Hashtbl.find rooms_by_name name
  with _ ->
      let rec room = {
          room_room = room_impl;
          room_name = name;
          room_nusers = 0;
          room_users = [];
          room_messages = [];
        } and 
        room_impl = {
          dummy_room_impl with
          impl_room_val = room;
          impl_room_ops = room_ops;
          impl_room_state = RoomPaused;
        }         
      in 
      room_add room_impl;
      Hashtbl.add rooms_by_name name room;
      room
      
      
(* Key is (client_name, orig_filepath, size) *)
let (files_by_key : (string * string * int64, SlskTypes.file) Hashtbl.t) = Hashtbl.create 47
let current_files = ref []

let min_range_size = megabyte

let new_file file_id name file_size user group =
  let file_chunk_size =
    max megabyte (
      1L ++ file_size // (max 5L (1L ++ file_size // (megabytes 5)))
    )
  in
  let file_temp = Filename.concat !!temp_directory 
      (Printf.sprintf "SLSK-%s" (Md4.to_string file_id)) in
  let current_size =
    try
      Unix32.getsize file_temp
    with e -> Int64.zero
  in

  let t = Unix32.create_rw file_temp in
  let rec file = {
      file_file = file_impl;
      file_id = file_id;
      file_clients = [];
      file_assocs_client_orig_filepath = [];
      file_swarmer = None;
      file_uploaded = Int64.zero;
      file_session_uploaded = Int64.zero;
      file_session_downloaded = Int64.zero;
      file_shared = None;
    } and file_impl =  {
      (dummy_file_impl ()) with
      impl_file_owner = user;
      impl_file_group = group;
      impl_file_fd = Some t;
      impl_file_size = file_size;
      impl_file_val = file;
      impl_file_ops = file_ops;
      impl_file_age = last_time ();
      (* name is the commit name; can be renamed via ui *)
      impl_file_best_name = name;
    }
  in
  let state =
    if current_size = file_size then
      FileDownloaded
    else
      begin
        let kernel = CommonSwarming.create_swarmer file_temp file_size in
        let swarmer =
          CommonSwarming.create kernel (as_file file.file_file) file_chunk_size
        in
        file.file_swarmer <- Some swarmer;
        CommonSwarming.set_verifier swarmer ForceVerification;
        CommonSwarming.set_verified swarmer (fun nblocks num -> file_must_update file);
        current_files := file :: !current_files;
        FileDownloading
      end
  in
  file_add file_impl state;
  file

  let new_file file_id client_name stored_orig_filepath file_size user group =
  let key = (client_name, stored_orig_filepath, file_size) in
  try
    Hashtbl.find files_by_key key
  with _ ->
      let file = new_file file_id (Filename2.basename stored_orig_filepath) file_size user group in
      Hashtbl.add files_by_key key file;
      file

let find_file client_name stored_orig_filepath filesize =
  try 
    let file = Hashtbl.find files_by_key (client_name, stored_orig_filepath, filesize) in
    if (file_size file) = filesize
    then Some file
    else None
  with _ -> None


let new_upfile (sh : CommonUploads.shared_file) fd =
  (* new_file but for uploads:
     - is not registered in any hashtbl
     - has file_shared set
     - user that owns the file is always admin (and group is admin default group)
     - passed fd is expected to be read only (e.g. created with Unix32.create_ro)
     note: fullname is in sh.shared_impl, and is used to create the passed ro fd
     ---
     TODO is this func strictly necessary nowadays? re-check where you call it
          maybe I could probably pass by with just the fd.
  *)
  let user = CommonUserDb.admin_user ()
  in
  let filename = Filename.basename (shared_fullname (as_shared sh.shared_impl))
  in
  let rec file = {
      file_file = file_impl;
      file_id = Md4.null;
      file_clients = [];
      file_assocs_client_orig_filepath = [];
      file_swarmer = None;
      file_uploaded = Int64.zero;
      file_session_uploaded = Int64.zero;
      file_session_downloaded = Int64.zero;
      file_shared = Some sh;
  } and file_impl = {
      (dummy_file_impl ()) with
      impl_file_owner = user;
      impl_file_group = user.user_default_group;
      impl_file_fd = Some fd;
      impl_file_size = Unix32.getsize64 fd;
      impl_file_val = file;
      impl_file_ops = file_ops;
      impl_file_age = last_time ();
      impl_file_best_name = filename;
      impl_file_received = Int64.zero;
      impl_file_downloaded = Int64.zero;
  } in
  file

let client_filename_up_opt c =
    (match c.client_up_file with
    | Some file -> Some (file_best_name (as_file file.file_file))
    | _ -> None )

let client_shares_queue c =
  (Fifo.to_list c.client_up_requests)

let client_files_queue c =
  let rec get_f lst =
    match lst with 
    | [] -> []
    | (sh,peer_sh_name) :: tail ->
      match sh.shared_impl.impl_shared_file with
      | None   -> get_f tail
      | Some f -> f :: get_f tail
  in
  get_f (client_shares_queue c)

let client_location_kind c =
  let ip,port = match c.client_addr with Some (ip,port)->ip,port |None->Ip.null,0
  in
  match c.client_p_init with
  (* these combinations try to express firewalled client or not
     regardless who initiated the conn; I assume we want that;
     note that MeSentConnectToPeerWaiting does not really assure anything
  *)
  | None | Some MeSentPeerInit _ | Some MeRecvPeerInit _ ->
    Known_location (ip, port)
  | Some MeSentConnectToPeer _ 
  | Some MeSentConnectToPeerWaiting _
  | Some MeRecvConnectToPeer _ ->
    Indirect_location (c.client_name, Md4.null, ip, port)

let client_type_tags_to_str c =
  let c = (as_client c.client_client) in
  List.filter_map (fun f -> f c) [
    (fun c -> if (is_friend c) then Some "friend" else None);
    (fun c -> if (is_contact c) then Some "contact" else None);
    (fun c -> if (is_nolimit c) then Some "nolimit" else None);
    (fun c -> if (is_initialized c) then Some "initialized" else None);
    (fun c -> if (is_must_browse c) then Some "must_browse" else None);
  ]

let info_files_this_client_is_source c =
    let list = ref [] in
    Hashtbl.iter (fun _ slsk_file ->
      let file = (as_file slsk_file.file_file) in
      List.iter (fun file_c ->
        if c.client_name = file_c.client_name
           && match file_state slsk_file with
              | FileNew|FileDownloading|FileQueued|FilePaused|FileAborted _ ->
                true
              | _ -> false (* if already downloaded, shared, or cancelled *)
        then begin
          let orig_filepath = file_orig_filepath_from_client c.client_name slsk_file in
          let size = (file_size slsk_file) in
          let best_name = file_best_name file in
          let id = file_num slsk_file in
          let state = string_of_state ( file_state slsk_file ) in
          list := (c.client_name,orig_filepath,size,best_name,id,state) :: !list
        end
      ) slsk_file.file_clients
    ) files_by_key;
    !list


let upload_token_to_filename c token =
    match c.client_up_state with
    | UploadIdle | UploadsQueued ->
      None
    | UploadWaiting  (stored_token,sh, peer_sh_name, _) ->
      if stored_token = token
      then Some (sh, peer_sh_name) else None
    | UploadAccepted (stored_token, sh, peer_sh_name) ->
      if stored_token = token
      then Some (sh, peer_sh_name) else None
    | Uploading      (stored_token, sh, peer_sh_name, _) ->
      if stored_token = token
      then Some (sh, peer_sh_name) else None


let is_upload_requested_or_processing c filename =
    (* respond None if we do not share this filename at all;
       otherwise responde the CommonUpload shared record plus
       a boolean indicating if it is queued (in c.client_up_requests)
       and another boolean indicating if otherwise it progressed from there
       and is being processed (c.client_up_state referst to it)
    *)
    let filename_pathfix = slasher filename in
    (match (
      try
        Some (CommonUploads.find_by_name filename_pathfix)
      with Not_found -> None
    ) with
      | None ->
        None
      | Some sh ->
      (*let requested_already =
          match List.mem_assoc sh (Fifo.to_list c.client_up_requests) *)
        let requested_already =
          match List.find_opt ( fun (stored_sh,_) ->
            sh == stored_sh
          ) (Fifo.to_list c.client_up_requests)
          with None -> false | _ -> true
        in
        let being_processed_already =
            match c.client_up_state with
            | UploadWaiting  (_, _, peer_sh_name,  _) -> if peer_sh_name = filename then true else false
            | UploadAccepted (_, _, peer_sh_name)     -> if peer_sh_name = filename then true else false
            | Uploading      (_, _, peer_sh_name, _)  -> if peer_sh_name = filename then true else false
            | _ -> false
        in 
        Some (sh, requested_already, being_processed_already)
    )

let c_upload_state_to_str c =
  let cl  = Printf.sprintf "\n client: %s" c.client_name in
  let st  = Printf.sprintf "\n  .client_up_state: %s"
            (slsk_upload_state_to_str c.client_up_state) in
  let pos = Printf.sprintf "\n  .client_up_pos: %Ld"
            c.client_up_pos in
  let epo = Printf.sprintf "\n  .client_up_endpos: %Ld"
            c.client_up_endpos in
  let rat = Printf.sprintf "\n  .client_up_rate: %Ld"
            c.client_up_rate.rate in
  let tou = Printf.sprintf "\n  .client_up_timeout_enabler: %b"
            !(c.client_up_timeout_enabler) in
  let fil = Printf.sprintf "\n  .client_up_file: \"%s\""
            (match c.client_up_file with
               None -> ""
             | Some f -> file_best_name (as_file f.file_file)
            )
  in
  let que =
    Printf.sprintf "\n  .client_up_requests: %s"
      (List.fold_left (fun (accum:string) ((sh:CommonUploads.shared_file),_) ->
         accum ^ "    \"" ^ sh.shared_codedname ^ "\",\n"
       ) "\n" (Fifo.to_list c.client_up_requests)
      )
  in
  Printf.sprintf "client upload info:%s" (cl ^ st ^ pos ^ epo ^ rat ^ tou ^ fil ^ que)


let sanitize s =
    let filtered = "\"" in
    (* Used before sending a search,
       and before executing a search request in our shares store *)
    let charlist = ref [] in
    let found = ref false in
    for i = 0 to ( (String.length s) -1) do
        let ch = String.get s i in
        for j = 0 to ( (String.length filtered) -1) do
            if ch = (String.get filtered j) then found := true
        done;
        if not (!found) then charlist := !charlist @ [ch];
        found := false
    done;
    let str = String.of_seq (List.to_seq !charlist) in
    str
    (* TODO I could additionally also forbide from a list of words *)
    (* TODO also take a look to Filename2.normalize *)



let slsk_upload_counter = ref Int64.zero
let slsk_download_counter = ref Int64.zero

(* TODO slsk client brands stuff
let count_filerequest c =
  let i = brand_to_int c.client_brand in
  stats_array.(i).brand_filerequest <- stats_array.(i).brand_filerequest + 1;
  !!gstats_array.(i).brand_filerequest <- !!gstats_array.(i).brand_filerequest + 1
*)

let count_download c v =
  (* TODO slsk client brands stuff
  let i = brand_to_int c.client_brand in
  stats_array.(i).brand_download <- stats_array.(i).brand_download ++ v;
  !!gstats_array.(i).brand_download <- !!gstats_array.(i).brand_download ++ v;
  *)
  c.client_total_downloaded <- c.client_total_downloaded ++ v;
  c.client_session_downloaded <- c.client_session_downloaded ++ v;
  slsk_download_counter := !slsk_download_counter ++ v;
  check_client_country_code c;
  CommonStats.global_count_download network c.client_country_code v

let count_upload c v =
  (* TODO slsk client brands stuff
  let i = brand_to_int c.client_brand in
  stats_array.(i).brand_upload <- stats_array.(i).brand_upload ++ v;
  !!gstats_array.(i).brand_upload <- !!gstats_array.(i).brand_upload ++ v;
  *)
  c.client_total_uploaded <- c.client_total_uploaded ++ v;
  c.client_session_uploaded <- c.client_session_uploaded ++ v;
  slsk_upload_counter := !slsk_upload_counter ++ v;
  check_client_country_code c;
  CommonStats.global_count_upload network c.client_country_code v

let local_mem_stats level buf =
    (* TODO add more useful stats worked out along testing;
       note shares: we use  common code for shares, see
                    CommonUploads and CommonShared
    *)
    let c_list = (Hashtbl2.to_list clients_by_name) in
    let c_list_len = List.length c_list in
    Printf.bprintf buf "Soulseek statistics:\n";
    Printf.bprintf buf "  servers_by_addr: %d\n"
                        (Hashtbl.length servers_by_addr);
    Printf.bprintf buf "  users_by_name:   %d\n" (Hashtbl.length users_by_name);
    Printf.bprintf buf "  clients_by_name: %d\n" c_list_len;
    Printf.bprintf buf "  async_tasks:     %d, c#max: %d, c#avg: %f\n"
                          (List.fold_left (fun accum c -> 
                               accum + (List.length c.client_async_tasks)
                             ) 0 c_list
                          )
                          (List.fold_left max 0 (
                             List.map (fun c ->
                               List.length c.client_async_tasks) c_list
                             )
                          )
                          (if c_list_len <> 0 then begin
                            (List.fold_left
                               (fun (x:float) (c:SlskTypes.client) ->
                                  x +. (float_of_int
                                          (List.length c.client_async_tasks))
                              ) 0.0 c_list
                            )
                            /.
                            (float_of_int c_list_len)
                           end else 0.0
                          );
    Printf.bprintf buf "  results_by_file: %d\n"
                          (Hashtbl.length results_by_file);
    Printf.bprintf buf "  result_sources:  %d, matchset#max:   %d\n"
                          (Hashtbl.length result_sources)
                          (List.fold_left max 0 (
                             List.map (fun matches_group ->
                               List.length !matches_group
                             ) (Hashtbl2.to_list result_sources))
                          );
    Printf.bprintf buf "  rooms_by_name:   %d\n"
                          (Hashtbl.length rooms_by_name);
    Printf.bprintf buf "  files_by_key:    %d\n"
                          (Hashtbl.length files_by_key);
    ()


let _ =

  (*************************************************************
  
  Define a function to be called when the "mem_stats" command
    is used to display information on structure footprint.
  
  **************************************************************)
  Heap.add_memstat "SoulseekGlobals" local_mem_stats
