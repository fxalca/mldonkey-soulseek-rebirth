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
open CommonOptions
open SlskProtocol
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
open CommonServer
open SlskTypes
open SlskOptions
open SlskGlobals
open TcpBufferedSocket
open SlskProtocol
open SlskClients

let no_retry = ref false
  
let disconnect_server s r =
  match s.server_sock with
    NoConnection -> ()
  | ConnectionWaiting token ->
      cancel_token token;
      s.server_sock <- NoConnection
  | Connection sock ->
      connection_failed s.server_connection_control;
      close sock r;
      s.server_sock <- NoConnection;
      set_server_state s (NotConnected (r, -1));
      connected_servers := List2.removeq s !connected_servers

let server_to_client s m sock =

  let server_name_ip_port = Printf.sprintf "\"%s\" (%s:%d)"
      s.server_name
      (try
        Ip.string_of_addr s.server_addr
       with _ ->
        let ip,_,_,_ = ip_port_from_sock sock in
        ip
      )
      s.server_port
  in
  
  if !verbose_msg_servers then begin
      lprintf_nl "IN< Message from server %s:" server_name_ip_port;
      S2C.print m;
    end;
  
  match m with
  (* note: it could still not connect by the server
     disconnecting silently, with no LoginAck back to us *)
  | S2C.LoginAckReq t ->
      let mask_msg_id = (Printf.sprintf "server_%s_ok_login_greetings"
                                         s.server_name)
      in
      let mask_msg_duration = 24*60*60*7 (*1 week in secs*) in
      set_rtimeout sock 300.;
      (match t with
        | S2C.LoginAck.Success payload ->
          if payload.md5ofpass = (String.sub (
                                   Md4.Md5Ext.to_hexa_case false (
                                     Md4.Md5Ext.string (
                                       Charset.Locale.to_utf8 !!password
                                     )
                                   )
                                 ) 0 32)
          then begin
            set_server_state s Connected_initiating;
            lprintf_nl "Login successful. Server=%s, banner=\"%s\""
                        server_name_ip_port payload.banner;
            let greeting_to_console () =
              CommonEvent.add_event (Console_message_event
               (Printf.sprintf "\n%s Soulseek server %s LoginAck greeting: \"%s\"\n"
                 (log_time ()) server_name_ip_port payload.banner))
            in
            if !!mask_msg && can_mask_msg mask_msg_id mask_msg_duration
            then () else greeting_to_console ();

            if payload.is_slsk_supporter
            then server_send sock (C2S.CheckPrivilegesReq ());
            server_send sock (C2S.SetWaitPortReq !!slsk_port);
            server_send sock (C2S.SetStatusReq {
              status = (match !!status_on_slsk_net with
                        | 0 -> Offline
                        | 1 -> Away
                        | 2 -> Online);
            });
            let ndirs, nfiles =
              (* note: first login might happen before
                 all shared files are found, so only later
                 auto relogins would end sending precise figures *)
              num_sh_dirs_files
                (CommonUploads.shared_tree.shared_dirname,
                 CommonUploads.shared_tree
                )
                [] 0 0
            in
            server_send sock (C2S.SharedFoldersFilesReq {
              ndirs=ndirs;
              nfiles=nfiles;
            })
          (*server_send sock (C2S.WatchUserReq {...;})     <--- this would go here once we give support *)
          end else begin
            let msg = Printf.sprintf "Incorrect password md5 check sent back by LoginAck, disconnecting. Server=%s, md5=%s"
                                     server_name_ip_port payload.md5ofpass
            in
            lprintf_nl "Error: %s" msg;
            disconnect_server s (Closed_for_error msg)
          end
        | S2C.LoginAck.Failure reason ->
            lprintf_nl "Login rejected. Server=%s, reason=%s"
                        server_name_ip_port reason;
            CommonEvent.add_event (Console_message_event
             (Printf.sprintf "\n%s Failed login from soulseek server: %s\n"
                              (log_time ()) reason));
            reset_mask_msg mask_msg_id;
            (*The other valid reasons are INVALIDUSERNAME, INVALIDVERSION*)
            no_retry := (reason = "INVALIDPASS");
            disconnect_server s (Closed_for_error reason)
      )
  | S2C.ConnectToPeerReq t ->
      let module C = S2C.ConnectToPeer in
      if t.C.conn_type = "P" || t.C.conn_type = "F" 
      then begin
        let c = new_client t.C.name in
        let server_ip_port = Printf.sprintf "%s:%d"
                               (Ip.to_string (peer_ip sock)) (peer_port sock)
        in
        let client_ip_port = Printf.sprintf "%s:%d"
                               (Ip.to_string t.C.ip) t.C.port
        in
        let call_connect c =
          (* we allow this for P conn; note ip:port will be different
             if P happens by PeerInit or by ConnectToPeer - e.g.
             port difference - so this local func must be called after
             checking if client is already P connected
             (e.g. by PeerInit) *)
          let allow_change_ip_port =
            t.C.conn_type = "P"
            && (match c.client_peer_sock with Connection _ -> false | _ -> true)
          in
          if allow_change_ip_port then begin
            if !verbose_msg_servers then
               (match c.client_addr with
                | None -> ()
                | Some (ip_stored,port_stored) ->
                  if (ip_stored,port_stored) <> (t.C.ip, t.C.port)
                  then lprintf_nl "changing peer address from <ConnectToPeer \"\%s\". Client=\"%s\", address_old=%s, address_new=%s:%d"
                       t.C.conn_type c.client_name
                       (Printf.sprintf "%s:%d"
                         (Ip.to_string ip_stored) port_stored)
                       (Ip.to_string t.C.ip) t.C.port
               );
            c.client_addr <- Some (t.C.ip, t.C.port);
          end;
          if !verbose_msg_servers then
             lprintf_nl "Connect sending >PeerPierceFirewall \"%s\". Client=\"%s\" (%s), token=%d, requestor_server=\"%s\" (%s)"
                        t.C.conn_type t.C.name client_ip_port t.C.token
                        s.server_name server_ip_port;
              SlskClients.connect_pierced
                c t.C.ip t.C.port t.C.token t.C.conn_type s
        in
        if t.C.conn_type = "P" then begin
           match c.client_peer_sock with
           | Connection _ ->
             if !verbose_msg_servers then
               lprintf_nl "Recv <ConnectToPeer \"%s\", but already connected. Client=\"%s\" (%s), state=\"%s:%s\", token=%d, requestor_server=\"%s\" (%s)"
                           t.C.conn_type 
                           t.C.name client_ip_port 
                           (peer_sock_state_to_str c.client_peer_sock)
                           (p_init_state_to_str c.client_p_init)
                           t.C.token s.server_name server_ip_port 
             (* note multiserver: if peer and me are connected to multiple
                servers and peer sends ConnToPeer to them, we would receive
                them but only one would connect and rest would end here *)
           | ConnectionWaiting _ ->
             (* This client state when conn is queued is only possible if
                we initiate the conn, not when received in listen port
                (in that case is either accepted or dropped)
                Now, the peer would send a PeerInit and a ConnectToPeer
                to try connecting.
                
                In this line we are handling the ConnectToPeer
                initiating a conn but we have found the client is
                in ConnectionWaiting already, but we can not think that
                is caused by the simultaneous PeerInit from peer since
                that never produces, we have said, a
                ConnectionWaiting state since is a received conn.

                So this is only when we are also trying doing
                PeerInit to the peer and tried first. But our conn is
                queued, so if our tries have reached the max conns, why
                to deal with the peer ones that happened after;
                seems sane to not continue with peer ones and leave ours
                more time to succeed. So we just inform:
             *)
             if !verbose_msg_servers then
               lprintf_nl "Recv <ConnectToPeer \"%s\", but already ConnectionWaiting. Client=\"%s\" (%s), token=%d, requestor_server=\"%s\" (%s)"
                           t.C.conn_type t.C.name client_ip_port t.C.token
                           s.server_name server_ip_port
           | NoConnection ->
             if !verbose_msg_servers then
               lprintf_nl "Recv <ConnectToPeer \"%s\". Client=\"%s\" (%s), token=%d, requestor_server=\"%s\" (%s)"
                           t.C.conn_type t.C.name client_ip_port t.C.token
                           s.server_name server_ip_port;
             call_connect c
        end;
        if t.C.conn_type = "F" then begin
           if !verbose_msg_servers then
             lprintf_nl "Recv <ConnectToPeer \"%s\". Client=\"%s\" (%s), token=%d, requestor_server=\"%s\" (%s)"
                         t.C.conn_type t.C.name client_ip_port t.C.token
                         s.server_name server_ip_port;
           call_connect c
        end
      end
      else begin
        server_send sock (
          C2S.CantConnectToPeerReq {token=t.C.token; user=(Some t.C.name);}
        )
      end
  | S2C.CantConnectToPeerReq t ->
    if !verbose_msg_servers
    then lprintf_nl "Recv CantConnectToPeer: %stoken=%d" 
           (match t.user with
            | None -> ""
            | Some user -> Printf.sprintf "client=\"%s\", " user
           )
           t.token;
    (* Also inform this connection try did not succeeded *)
    let c_opt =
        List.find_opt (fun c ->
          (match c.client_p_init with
          | Some (MeSentConnectToPeerWaiting waiting_token) ->
            t.token = waiting_token
          | _ ->
            false
          )
        ) (Hashtbl2.to_list clients_by_name)
    in
    (match c_opt with
    | None -> ()
    | Some c ->
      if (cancel_one_server_trying_init c) = 0
      then ko_connect_to_peer_try c
    )
  | S2C.PrivilegedUsersReq t ->
    s.server_nuserspriv <- Int64.of_int (List.length t.priv_usernames);
    (* not fully correct, but only value I can get,
       if there also were a priv/nonpriv ratio as well...
       Alt is to consider this misleading and just set 0 maybe.
    *)
    s.server_nusers <- s.server_nuserspriv
                                              
  | S2C.RoomListReq t ->
      (* Connected is set here since server automatically
         sent us the most populated rooms over 5 users after login
         (sometimes also the list of interests);
         you can also request the list explicitly,
         case where you will get the full list I believe. *)
      set_server_state s (Connected (-1));
      connected_servers := s :: !connected_servers;

      List.iteri (fun i (r:S2C.RoomList.room_info) ->
        if i < (!!max_create_room_per_server -1) then begin
          let room = new_room r.room_name in
          room.room_nusers <- r.room_nusers;
        end
      ) ( List.sort
          (fun (r1:S2C.RoomList.room_info) (r2:S2C.RoomList.room_info) ->
             r2.room_nusers - r1.room_nusers) t.rooms
        )
  | S2C.WishlistIntervalReq t -> ()

  | S2C.SayChatroomReq (room, user, message) ->
      begin
        let room = Hashtbl.find rooms_by_name room in
        let user = new_user user in
        room.room_messages <- room_new_message 
          (as_room room.room_room) (PublicMessage (user_num user, message))
        :: room.room_messages;
      end
  | S2C.PingReq t -> ()
  | S2C.GetUserStatsReq t -> ()
  | S2C.MessageUserReq t ->
    let c = new_client t.username in
    CommonRoom.private_message_from (as_client c.client_client) t.message;
    c.server_of_last_priv_msg <- (Some s);
    if !verbose_msg_servers
    then lprintf_nl "Received private message from peer. Client=\"%s\", message=\"%s\", server=%s, id=%d, timestamp=%d (%s), is_new=%b"
         t.username
         t.message
         s.server_name
         t.id
         t.timestamp
         (time_diff_to_str
           (float_of_int t.timestamp)
           (BasicSocket.current_time ())
         )
         t.is_new
  | S2C.UserJoinedRoomReq (room, user, _) ->
      let room = Hashtbl.find rooms_by_name room in
      let user = new_user user in
      room_add_user (as_room room.room_room) (as_user user.user_user)
  | S2C.UserLeftRoomReq (room, user) ->
      let room = Hashtbl.find rooms_by_name room in
      let user = new_user user in
      room_remove_user (as_room room.room_room) (as_user user.user_user)
      
  | S2C.JoinRoomReplyReq t ->
      let module J = S2C.JoinRoomReply in
      let room = Hashtbl.find rooms_by_name t.J.room in
      List.iter (fun u ->
          let user = new_user u.J.name in
          room_add_user (as_room room.room_room) (as_user user.user_user)
      ) t.J.users
      
  | S2C.GetPeerAddressReplyReq (name, ip, port) ->
        (try
          let c = Hashtbl.find clients_by_name name in
          (* We could make settting IP more stable if we don't change
             it if already Connected; this also might help making the IP more
             consistent if we query multiple servers
             and each one sees a diff IP *)
          (match c.client_peer_sock with Connection _ -> () | _ ->
            if !verbose_msg_servers then
               (match c.client_addr with
                | None -> ()
                | Some (ip_stored,port_stored) ->
                  if (ip_stored,port_stored) <> (ip, port)
                  then if !verbose_msg_servers then
                       lprintf_nl "changing peer address from <GetPeerAddressReply. Client=\"%s\", address_old=%s, address_new=%s:%d"
                         c.client_name
                         (Printf.sprintf "%s:%d"
                           (Ip.to_string ip_stored) port_stored)
                         (Ip.to_string ip) port
               );
            c.client_addr <- Some (ip, port)
          );
          (* There might be client's async tasks
             waiting for this event to happen: *)
          if !verbose_msg_servers
          then lprintf_nl "Recv <GetPeerAddressReply, running PeerInit async tasks. Client=\"%s\""
                           name;
          (try
            consume_async_task_by_id c (
              PeerInitAfterPeerAddrResolv (c.client_name, None)
            );
          with e ->
            if !verbose_msg_servers then
            lprintf_nl "Error: consuming of PeerInitAfterPeerAddrResolv async task excepted. Client=\"%s\", reason=%s"
                       name (Printexc2.to_string e)
          )
        with Not_found ->
          if !verbose_msg_servers then
          lprintf_nl "Recv <GetPeerAddressReply but client not known. Client=\"%s\"" name
        )
  | S2C.FileSearchReq t ->
    let sort_files files =
      (* TODO we could sort using anything more relevant than alphabetically,
         e.g. based in requests is possible? *)
      List.sort (fun (f1:C2C.file) (f2:C2C.file) ->
        String.compare f1.file_name f2.file_name
      ) files
    in
    let matching_shares = ref [] in
    (match check_excluded_search_phrases s.server_name t.words with
    | Some excluded_search_phrase ->
        if !verbose_msg_servers then
          lprintf_nl "Discarded recv <FileSearchReq, matches an excluded search phrase. Server=%s, phrase=%s"
                     s.server_name t.words
    | None ->
      let words_safe = sanitize t.words in
      let q =
        let build_q () =
          match String2.split_simplify words_safe ' ' with
            [] -> raise Not_found
          | s :: tail ->
              List.fold_left (fun q s ->
                  QAnd (q, (QHasWord s))
              ) (QHasWord s) tail
            (* TODO I could check for -word and build that accordingly
               as a QAndNot, etc. Improve in gnl *)
        in
        (try
          Some (build_q ())
         with _ -> None
        )
      in
      (match q with
      | None -> ()
      | Some q ->
        List.iter (fun (shared_file, _) ->
          matching_shares := shared_file :: !matching_shares 
        ) ( CommonUploads.query q);
        let results = List.map (
          fun (up_sh_file : CommonUploads.shared_file) : C2C.file ->
            let sh = (as_shared up_sh_file.shared_impl) in
            {
              file_code   = 1;
              file_name   = (shared_codedname sh);
              file_size   = (shared_size sh);
              (*TODO complete?; I also read that mp3 is required
                by SoulseekNS to show attrbs? *)
              file_format = (Filename.extension (shared_codedname sh));
              (* TODO do we have common code to extract
                 tags info from shared files? *)
              file_tags   = [];
            }
          ) !matching_shares
        in
        if !verbose_msg_servers then
           lprintf_nl "Recv <Filesearch request, processing found %d results. Client=\"%s\", id=%d, words=\"%s\""
           (List.length results) t.username t.id t.words;
        if (List.length results) > 0 then begin
          let msg = C2C.FileSearchResultReq {
                user           = local_login ();
                id             = t.id;
                results        = sort_files results;
                has_slots_free =
                  (Intmap.length !CommonClient.uploaders) < !!max_upload_slots;
                avg_speed      = Int64.to_int !!average_upload_speed;
                queue_size     =
                  (Intmap.length !CommonUploads.pending_slots_map);
                unknown        = 0;
                locked_results = [];
          } in
          let c = new_client t.username in
          if !verbose_msg_servers then begin
             lprintf_nl "Replying >FileSearchResult. Client=\"%s\", id=%d"
                         t.username t.id;
          end;
          SlskClients.p_connect_anyhow c [msg]
        end
        )
      )
  | ParentMinSpeedReq t -> ()
  | ParentSpeedRatioReq t -> ()
  | CheckPrivilegesReq t ->
    (* just print to console, not sure what else to do *)
    let mask_msg_id = (Printf.sprintf "server_%s_privi_seconds" s.server_name)
    in
    let mask_msg_duration = 24*60*60 (*1 day in secs*)
    in
    let privil_seconds_to_console () =
      let days = t.seconds_left / (60*60*24) in
      let hours = (t.seconds_left mod (60*60*24)) / (60*60) in
      CommonEvent.add_event (Console_message_event
        (Printf.sprintf "\n%s Seconds left as privileged Soulseek user: %d seconds (about %d days and %d hours) \n"
                        (log_time ()) t.seconds_left days hours
        )
      )
    in
    if !!mask_msg && can_mask_msg mask_msg_id mask_msg_duration
    then () else privil_seconds_to_console ()
  | ExcludedSearchPhrasesReq t ->
    add_excluded_search_phrases s.server_name t.phrases
  | _ -> 
      if !verbose_msg_servers then begin
        lprintf_nl "Unhandled message from server:";
        SlskProtocol.S2C.print m;
      end
      
let connect_server s = 
  let conn_policy_nolimited = can_open_connection connection_manager in
  if conn_policy_nolimited then
   begin
    Ip.async_ip_of_addr s.server_addr (fun ip ->      
      match s.server_sock with
      | NoConnection ->
          if can_open_connection connection_manager then
            let ctoken = 
              add_pending_connection connection_manager (fun ctoken ->
                  s.server_sock <- NoConnection;
                  try
                    connection_try s.server_connection_control;
                    let sock = TcpBufferedSocket.connect 
                      ctoken "slsk-to-server" 
                        (Ip.to_inet_addr ip)
                      s.server_port (fun _ _ -> ())
                    in
                    
                    let server_name_ip_port = Printf.sprintf "\"%s\" (%s:%d)"
                        s.server_name
                        (try
                          Ip.string_of_addr s.server_addr
                         with _ ->
                          let ip,_,_,_ = ip_port_from_sock sock in
                          ip
                        )
                        s.server_port
                    in

                    let if_next_msg_len_given_by_parser_ref : int option ref =
                      ref None
                    in
                    let allow_1byte_opcodes = false in
                    set_reader sock (
                      soulseek_handler_generic
                        if_next_msg_len_given_by_parser_ref
                        allow_1byte_opcodes
                        S2C.parse
                        (server_to_client s)
                    );
                    
                    set_server_state s Connecting;
                    set_read_controler sock download_control;
                    set_write_controler sock upload_control;
                    
                    set_rtimeout sock 20.;
                    set_handler sock (BASIC_EVENT RTIMEOUT) (fun s ->
                        lprintf_nl "Connection timeout for server %s"
                                    server_name_ip_port;
                        close s Closed_for_timeout
                    );
                    set_closer sock (fun _ r -> disconnect_server s r);
                    s.server_nick <- 0;
                    s.server_sock <- Connection sock;
                    let module L = C2S.Login in
                    let u = Charset.Locale.to_utf8 (local_login ()) in
                    let p = Charset.Locale.to_utf8 !!password in
                    server_send sock (
                      C2S.LoginReq {
                        L.username = u;
                        L.password = p;
                        (* What client version we should send to the server:
                           - in 2025 Nicotine+ sends 160.2,
                           - and SoulseekNS/SoulseekQT sends 157.m
                             where minor is 17 (157ns13c), 19 (157ns13e)
                             or higher if QT
                           - mlnet slsk implementation in the 2000's
                             used L.version = 156 (no minor version at the time)
                             following pyslsk and for a server no longer exists,
                             see https://www.slsknet.org/news/faq-page#t10n761
                           ... I change old value to follow Nicotine+ ones, seem to work:
                        *)
                        L.version = 160;
                        L.md5ofuserandpass = String.sub (
                          Md4.Md5Ext.to_hexa_case false (
                            Md4.Md5Ext.string (u^p)
                          )
                        ) 0 32;
                        L.minor_version = 2;
                      }
                    );
                  with e -> 
                      lprintf_nl "%s:%d IMMEDIAT DISCONNECT %s"
                        (Ip.string_of_addr s.server_addr) s.server_port
                        (Printexc2.to_string e);
                      disconnect_server s (Closed_for_exception e)
              ) in
            s.server_sock <- ConnectionWaiting ctoken;
      | _ -> ()
    ) (fun _ -> ())
   end
  else lprintf_nl "Connecting to server not allowed. Server=%s, reason=\"connection policy checks: limited=%b\""
                     s.server_name conn_policy_nolimited
  
let recover_files () = ()
 
let ask_for_file file =
  List.iter (fun c ->
      let orig_filepath =
        try
          List.assoc c.client_name file.file_assocs_client_orig_filepath
        with e ->
          failwith (Printf.sprintf "%s exception while extracting an orig_filepath using peer name from file.file_assocs_client_orig_filepath. Client=\"%s\", file=\"%s\""
                   (Printexc2.to_string e)
                   c.client_name
                   (file_best_name (as_file file.file_file)))
      in
      try
        List.iter (fun (f,fn) ->
          lprintf_nl "Asking for download. File=\"%s\", size=%Ld, num=%d, clients=\"%s\""
                      (file_best_name (as_file f.file_file))
                      (file_size f)
                      (file_num f)
                      (List.fold_left (fun (accum:string) (c_name,_) ->
                         accum ^  ", " ^ c_name
                       ) (fst (List.hd f.file_assocs_client_orig_filepath))
                         (List.tl f.file_assocs_client_orig_filepath)
                      );
          if !verbose_download then begin
            lprintf "   targN-> \"%s\"\n    regN-> \"%s\"\n   regFN-> \"%s\"\n regFN:c->\n%s"
            (file_best_name (as_file f.file_file))
            (file_best_name (as_file file.file_file))
            fn
            (List.fold_left (fun (accum:string) (cname,orig_fn) ->
              accum ^ "           \"" ^ orig_fn ^ "\" <-> \"" ^ cname ^ "\"\n"
             ) "" f.file_assocs_client_orig_filepath
            )
          end
        ) c.client_down_registered;
        if not (List.mem_assoc file c.client_down_registered) then begin
          c.client_down_registered <- c.client_down_registered @ [(file, orig_filepath)]
        end;
        (* I should send TransferQueue weather I have received
           a TransferRequest from peer or not; so peer will handle
           if nothing should be done, or restart a TransferRequest
           or what *)
        SlskClients.p_connect_anyhow c [
          C2C.TransferQueueReq {
            filename = orig_filepath
          };
          C2C.PlaceInQueueRequestReq {
            filename = orig_filepath
          };
        ]
      with e ->
          lprintf_nl "Exception in ask_for_file. Exception=%s"
            (Printexc2.to_string e)
  ) file.file_clients

let ask_for_files () =
  let n_files = Hashtbl.length files_by_key in
  if n_files <> 0
  then lprintf_nl "Asking for downloads(%d)..." n_files;
  Hashtbl.iter (fun _ file ->
    (* State set as early as in new_file initialization *)
    if file_state file = FileDownloading then
      try
        ask_for_file file
      with e -> lprintf_nl "%s" (Printexc2.to_string e)
  ) files_by_key

let servers_line = "--servers"
let slsk_kind =  "slsk_boot"
let slsk_kind_descr = "Soulseek servers boot URL"

let load_server_list_last = ref 0
let load_server_list _ filename = 
  load_server_list_last := last_time ();
  let s = File.to_string filename in
  try
    let s = String2.replace s '\r' "\n" in
    let find_server_line = ref false in
    List.iter (fun s ->
        if !find_server_line then
          if s = servers_line then
            find_server_line := false
          else ()
        else
        match String2.split_simplify s ':' with
          [_;_;server_name; server_port] -> 
            let port = int_of_string server_port in
            lprintf_nl "New server from config. Server=%s:%d" server_name port;
            (*
            main_server_name =:= server_name;
            main_server_port =:= port;
            *)
            ignore (new_server (Ip.addr_of_string server_name) port);
            
        | _ -> ()
    ) (String2.split_simplify s '\n')
  with _ ->
      lprintf_nl "Unable to parse soulseek server file %s" filename
  
let server_list = ref []

let update_server_list () =
  if !server_list = [] && not !no_retry then
    Hashtbl.iter (fun _ s ->
        server_list := s :: !server_list) servers_by_addr
    
let rec connect_servers () =
  if !connected_servers = [] then
    match !server_list with
      [] ->
        ()
(*        if !load_server_list_last + 600 < last_time () then
load_url slsk_kind "http://www.slsk.org/slskinfo2"; *)
    | s :: tail ->
        server_list := tail;
        connect_server s

let can_retry () =
  no_retry := false;
  update_server_list ()

let _ =
  CommonWeb.add_web_kind slsk_kind slsk_kind_descr load_server_list;
  option_hook login can_retry;
  option_hook global_login can_retry;
  option_hook password can_retry
