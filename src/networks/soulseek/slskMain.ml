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
open CommonNetwork
open CommonInteractive
open CommonGlobals
open CommonOptions
open CommonServer
open CommonTypes
open Options
open BasicSocket
open SlskTypes
open SlskGlobals
open SlskOptions  

let is_enabled = ref false
  
let disable enabler () =
  if !enabler then begin
      is_enabled := false;
      enabler := false;
      (match !listen_sock with
         None -> ()
       | Some sock -> TcpServerSocket.close sock Closed_by_user;
                      listen_sock := None;
      );
      Hashtbl2.safe_iter (fun s -> 
          SlskServers.disconnect_server s Closed_by_user)
      servers_by_addr;
(*  List.iter (fun file -> ()) !current_files; *)
      if !!enable_soulseek then enable_soulseek =:= false
    end
    
let enable () =
  if not !is_enabled then
    let enabler = ref true in
    is_enabled := true;
    network.op_network_disable <- disable enabler;

(*
  let main_server = new_server (new_addr_name !!main_server_name)
    !!main_server_port in
*)  
    if not !!enable_soulseek then enable_soulseek =:= true;

    add_timer 10. (fun _ -> SlskServers.update_server_list ());
    
    (* If src/network/<nets> complex options load after src/daemon/common/commonComplexOptions ones, see driverMain.ml,
       this code makes servers from soulseek.ini available after servers.ini ones are loaded/saved
       avoiding (addr, port) repetitions.
    *)
    List.iter (fun ( (server_name : string), (server_addr : string), (server_port : int), (server_info : string) ) ->
         let this_iteration_addrport = (Ip.addr_of_string server_addr, server_port) in
         let already_loaded = Hashtbl.mem SlskGlobals.servers_by_addr this_iteration_addrport in
         if not already_loaded then begin
             let t = (Ip.ip_of_addr (Ip.addr_of_string server_addr)) in (* DNS *)
             let valid_args = (Ip.valid t) && (server_port>0) && (server_port<65536) in
             if  valid_args then begin
                 let h = new_server (Ip.addr_of_string server_name) server_port in
                     h.server_name <- server_name;
                     h.server_addr <- Ip.addr_of_string server_addr;
                     h.server_port <- server_port;
                     h.server_info <- server_info;
                     ()
             end
         end else if !verbose then
             lprintf_nl "Discarding %s server, (addr, port) seems already loaded. Name=\"%s\", addr=\"%s\", port=%d, info=\"%s\")"
               (options_file_name servers_ini) server_name server_addr server_port server_info;
    ) @@ List.rev !!SlskComplexOptions.servers;
    
    add_session_timer enabler 5.0 (fun timer ->
        SlskServers.connect_servers ());
    
    add_session_timer enabler 300. (fun timer ->
        SlskServers.update_server_list ();
        SlskServers.recover_files ()
    );
    
    add_session_timer enabler 60. (fun timer ->
        SlskServers.ask_for_files ()
    );

    add_session_timer enabler client_async_tasks_period (fun timer ->
        SlskGlobals.async_tasks_handler ()
    );

    add_session_timer enabler progress_ul_period (fun timer ->
        (* TODO this call would need a mutex to avoid
           being called when previous run is unfinished, even
           if unlikely in normal circumstances *)
        SlskClients.upload_requests_handler ()
    );

    SlskClients.listen ();
(*  SlskServers.connect_server main_server; *)
(*  network.command_vm <- SlskInteractive.print_connected_servers *)
    ()
    
  
let _ =
  network.op_network_is_enabled <- (fun _ -> !! CommonOptions.enable_soulseek);
  option_hook enable_soulseek (fun _ ->
      if !CommonOptions.start_running_plugins then
        if !!enable_soulseek then network_enable network
      else network_disable network);
  network.op_network_update_options <- (fun _ -> ());
  network.op_network_save_sources <- (fun _ -> ());
(*
  network.op_network_load_simple_options <- (fun _ -> 
      try Options.load soulseek_ini
        with Sys_error _ ->
          SlskComplexOptions.save_config ()
);
  *)
  network.network_config_file <- [soulseek_ini];
  network.op_network_connected_servers <- (fun _ ->
      List2.tail_map (fun s -> as_server s.server_server) !connected_servers   
  );
  network.op_network_enable <- enable;
  network.op_network_info <- (fun n ->
      { 
        network_netnum = network.network_num;
        network_config_filename = (match network.network_config_file with
            [] -> "" | opfile :: _ -> options_file_name opfile);
        network_netname = network.network_name;
        network_netflags = network.network_flags;
        network_enabled = network_is_enabled network;
        network_uploaded = !slsk_upload_counter;
        network_downloaded = !slsk_download_counter;
        network_connected_servers = List.length !connected_servers;
      });
  CommonInteractive.register_gui_options_panel "Soulseek" 
  gui_soulseek_options_panel;

(*
Download the server list from:
  
https://slsknet.org/slskinfo2
*)



(*__ FULL SEARCH/LIST/DOWNLOAD/STATUS/CANCEL TEST __
  (* This is not our name in slsk net,
     but the internal mlnet user as per its multiuser feature *)
  let int_user = "admin" in
  let userdb = CommonUserDb.user2_user_find int_user in
  (* This calls user2_user_find <name> to find the userdb,
     and uses it to find ui_user *)
  let userui = CommonUserDb.find_ui_user int_user in
  let search_str = "ROSALIA preso" in
  let search_args = ["-network"; "Soulseek"; search_str;] in

  (* This is not necessary,
     but can be used for testing commands against an specific peer
     and for now this is called after connecting to server test later
   *)
  let peer = "mladz2" in
  let connect peer =
    let c = SlskClients.new_client peer in
    SlskClients.p_connect_anyhow c [
      (*SlskProtocol.C2C.GetSharedFileListReq,*)
      (*   (SlskProtocol.C2C.TransferRequestReq {
               direction = SlskProtocol.C2C.TransferRequest.Upload;
               token     = 301;
               filename  = "Music\\media\\black_screen.mp4";
               filesize  = Int64.of_int 44453;})
      *)
    ];
    (*
    SlskProtocol.server_send sock @@ SlskProtocol.C2S.GetPeerAddressReq peer;
    SlskProtocol.server_send sock @@ SlskProtocol.C2S.ConnectToPeerReq { token=105; name=peer; conn_type="P";}
    *)
  in
  let do_search search_args userdb userui =
    let query, net = CommonSearch.search_of_args search_args in
    let search_buf = Buffer.create 80 in
    let search =
      try
        Ok (CommonInteractive.start_search userui
          (let module G = GuiTypes in
          { G.search_num = 0;
            G.search_query = query;
            G.search_max_hits = 10000;
            G.search_type = RemoteSearch;
            G.search_network = net;
        }) search_buf)
      with e -> Error e
    in
    match search with
    | Error e ->
      Error e
    | Ok search ->
      userui.ui_last_search <- Some search;
      let s = Bytes.to_string (Buffer.to_bytes search_buf) in
      BasicSocket.add_timer 2. (fun timer ->
        SlskGlobals.lprintf_nl "TestSearch Buffer after 2s-> %s" s
      );
      Ok search
  in
  let listres userui =
    match userui.ui_last_search with
    | None -> Error (Failure "No last search found")
    | Some search -> 
      let search_num = search.search_num in
      let nresults = search.search_nresults in
      if nresults > 0 then begin
        SlskGlobals.lprintf_nl "Listing the %d results obtained from search %d"
                                nresults search_num;
        Intmap.iter ( fun n (m_ref, result) ->
            let result_info = CommonResult.IndexedResults.get_result result in
            SlskGlobals.lprintf_nl " %d/%d (%d-%s) -> %s"
              n !m_ref 
              result_info.result_source_network
              (try (CommonNetwork.network_find_by_num result_info.result_source_network).network_name with _ -> "?")
              (List.hd result_info.result_names)
        ) search.search_results;
        Ok search
      end else Error (Failure "No results found after search")
  in
  let dl search userui =
    try
      let n_dl =
        try 
          fst (Intmap.top search.search_results)
        with e -> failwith (Printf.sprintf "No search result found on time: %s"
                                            (Printexc2.to_string e))
      in
      let _, result1 = Intmap.find n_dl search.search_results in
      let result1_info = 
        try CommonResult.IndexedResults.get_result result1
        with e -> failwith "Get_result_info: %s" (Printexc2.to_string e)
      in
      SlskGlobals.lprintf_nl "Downloading %d -> %s:" n_dl (List.hd result1_info.result_names);
      let files1 =
        try CommonResult.result_download result1 [] false userui.ui_user
        with e -> failwith "Result_download: %s" (Printexc2.to_string e)
      in
      Ok files1
    with e -> Error (Failure (Printf.sprintf "Exception while downloading: %s"
                                             (Printexc2.to_string e)))
    (*List.iter start_download files1 ...
      this is to fork the dl visual app I don't use *)
  in
  let show_dl files1 userdb = 
    try
      let dl_list = CommonFile.user2_filter_files files1 userdb in
      let (gui_filelist : GuiTypes.file_info list) = List2.tail_map CommonFile.file_info dl_list in
      List.iter ( fun (f:GuiTypes.file_info) ->
        (* below, f is GuiTypes file_info type *)
        SlskGlobals.lprintf_nl "\n%s\n%d@%d Name:%s Size:%Ldbytes\n State:%s B/s:%.1f ActiveSources:%d/%d Availability:%s\n Age:%d LastSeen:%d\n User:%s Group:%s"
          (Printf.sprintf "Down: %.1f KB/s ( %d + %d ) | Up: %.1f KB/s ( %d + %d ) | Shared: %d/%s | Downloaded: %s | Uploaded: %s"
           (( (float_of_int !udp_download_rate) +. (float_of_int !control_download_rate)) /. 1024.0)
             !udp_download_rate
             !control_download_rate
           (( (float_of_int !udp_upload_rate) +. (float_of_int !control_upload_rate)) /. 1024.0)
             !udp_upload_rate
             !control_upload_rate
             !nshared_files
           (size_of_int64 !nshared_bytes)
           (size_of_int64 !download_counter)
           (size_of_int64 !upload_counter)
          )
          f.file_num f.file_network f.file_name f.file_size
          (string_of_state f.file_state) f.file_download_rate f.file_active_sources f.file_all_sources
          (List.map (fun fa ->
            match fa with
            | (n,s) ->
              Printf.sprintf "%d_%s" n s) f.file_availability |> String.concat ", "
          )
          f.file_age f.file_last_seen
          f.file_user f.file_group
      ) gui_filelist
    with e -> SlskGlobals.lprintf_nl "Exception showing downloads: %s"
                                     (Printexc2.to_string e)
  in
  let cancel files1 userdb =
    let userdb = CommonUserDb.user2_user_find int_user in
    let dl_list = CommonFile.user2_filter_files files1 userdb in
    List.iter (fun file ->
      try
        file_cancel file (CommonUserDb.user2_user_find int_user)
      with e ->
        SlskGlobals.lprintf_nl "Exception %s in cancel file %d"
          (Printexc2.to_string e) (CommonFile.file_num file)
    ) dl_list;
  in

  BasicSocket.add_timer 20.0 (fun timer -> 
    SlskGlobals.lprintf_nl "TEST::CONNECTING:";
    SlskGlobals.lprintf_nl "Connecting to server:";
    try
     let server = List.nth !SlskGlobals.connected_servers 0 in
     begin
      SlskGlobals.lprintf_nl "Server is \"%s\"" server.server_name;
      CommonGlobals.do_if_connected server.server_sock (fun sock -> 
  (*1. CONNECT *)
        SlskGlobals.lprintf_nl "Server is connected. Try finding and connecting to given peer, this is optional:";
        connect peer;
  (*2. SEARCH *)
        SlskGlobals.lprintf_nl "TEST::SEARCHING:";
        let search = do_search search_args userdb userui in
        match search with
        | Error e -> SlskGlobals.lprintf_nl "Search failed, stopping: %s"
                                             (Printexc2.to_string e)
        | Ok search ->
  (*3. LiST *)
          BasicSocket.add_timer 15. (fun timer ->
            SlskGlobals.lprintf_nl "TEST::LISTING:";
            (* Note that since I am not using driverInteractive,
               I can not suppose for instance that a ui_user
               gets filled with the last search it did,
               that does not happen auto but by the telnet functions
               that wrap the search.
               So, I have to take a look at those to know
               how to fully setup things so when I call the
               slskInteractive functions, they work.
            *)
            match listres userui with
            | Error e -> SlskGlobals.lprintf_nl "%s" (Printexc2.to_string e)
            | Ok _ ->
  (*4. DOWNLOAD *)
              SlskGlobals.lprintf_nl "TEST::DOWNLOADING:";
              (match dl search userui with
              | Error e -> SlskGlobals.lprintf_nl "%s" (Printexc2.to_string e)
              | Ok files1 ->
  (*5. VIEW DL *)
                BasicSocket.add_timer 1. (fun timer ->
                  SlskGlobals.lprintf_nl "TEST::VIEW DL:";
                  show_dl files1 userdb
                );
  (*6. CANCEL DL *)
                BasicSocket.add_timer 7. (fun timer -> 
                  SlskGlobals.lprintf_nl "TEST::CANCEL ALL DL's:";
                  cancel files1 userdb;
                );
  (*7. VIEW DL *)
                BasicSocket.add_timer 8. (fun timer ->
                  SlskGlobals.lprintf_nl "TEST::VIEW DL AFTER CANCELLING:";
                  show_dl files1 userdb
                )
              )
            );
          );
       end
      with e -> SlskGlobals.lprintf_nl "TEST::Overall download test failed: %s"
                                        (Printexc2.to_string e)
    );
*)
