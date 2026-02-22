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

open CommonInteractive
open Int64ops
open Printf2
open Md4
open CommonGlobals
open BasicSocket
open CommonOptions
open CommonComplexOptions
open CommonClient
open CommonFile
open CommonUser
open CommonRoom
open CommonServer
open CommonResult
open CommonTypes
open CommonSearch
open CommonShared
open CommonUploads
open Options
open SlskTypes
open SlskOptions
open SlskGlobals
open SlskProtocol
open SlskClients

let porttest_result = ref PorttestNotStarted

let download r db_user db_group =
(* Since soulseek proto nowadays both
   - does not provide checksums
     so it is not possible to identify two results from different clients as equal,
   - and it does not use pulling for dl,
     so it is not possible to request byte-ranges from different peers
     (instead the dl'er just received the file linearly from start).

   This means that it makes no sense yet to have files with multiple
   sources in soulseek since swarming is not supported by the protocol,
   and so our SlsksClients.Download.download_reader func does not do
   anything for that.

   To ensure the code creates different results and files from different
   clients we just need to keep results_by_file / files_by_key hashtbl's
   key to be the triplet: (client_name, orig_filepath, size); this:
   - would let us fail if exactly same result tries to be dl'ed while
     original is yet in FileDownloading state (after that, the file is
     removed from hashtbl and then it can be re-dl'ed without a core restart)
   - but also would let us accept same file and size from different clients
     as different dl's, so we can start both and see wich one starts
     earlier or with more bw etc;
   ...other behaviour such as accepting that two results with same filepath
   and size, or same filename and size identify same content seems not
   acceptable.

   Hence, in the abscense of checksums and byte-range pulling, we avoid
   multisource and sw behaves as described. The mentioned hashtbl key
   change implied modifying these funcs (and callers):
   SlskGlobals.new_result / SlskGlobals.new_file
*)
  let result_client_name =
    (* since result_sources key is (client,filepath,size), there
       should only be one element in the list List.hd acts on below *)
    List.hd (
      List.map (fun (user, filename) ->
        user.user_nick
      ) !(Hashtbl.find result_sources r.result_num)
    )
  in
  let result_orig_filepath = (List.hd r.result_names) in
  let file_best_name = Filename2.basename result_orig_filepath in
  if not (Hashtbl.mem
            files_by_key (result_client_name, result_orig_filepath, r.result_size)
  )
  then begin
      let file =
        new_file (Md4.random()) result_client_name result_orig_filepath r.result_size db_user db_group
      in
      begin
        try
          List.iter (fun (user, filename) ->
                  ignore (add_file_client file user result_orig_filepath);
          ) !(Hashtbl.find result_sources r.result_num);
        with e ->
          lprintf_nl "Exception while initiating download. Client=%s, result=\"%s\" (here \"%s\"), size=%LdB, exception=\"%s\""
                      result_client_name result_orig_filepath file_best_name r.result_size (Printexc2.to_string e)
      end;
      SlskServers.ask_for_file file;
      as_file file.file_file
  end else failwith (Printf.sprintf "Download already started. Client=\"%s\", result=\"%s\" (here \"%s\"), size=%Ld"
                                     result_client_name result_orig_filepath file_best_name r.result_size)
    
let value_to_addr v =
  match v with
    List [v1;v2] | SmallList [v1;v2] ->
      (Ip.of_string (value_to_string v1), value_to_int v2)
  | _ -> failwith "Options: Not an int32 pair"

let addr_to_value ip port =
  SmallList [string_to_value (Ip.to_string ip); int_to_value port]

let value_to_md4 v =
  Md4.of_string (value_to_string v)

let md4_to_value v =
  string_to_value (Md4.to_string v)

let client_to_value c =
  let name_value = string_to_value c.client_name
  in    
  (match c.client_addr with 
  (* we always resolve client name to ip and port, so keeping
     them in config is not really useful, name is enough *)
  | None -> 
    lprintf_nl "Warning: defaulting to 0.0.0.0:0 friend IP while saving to config. Friend=%s, reason=\"no addr set\""
                c.client_name;
    let client_addr_value = addr_to_value (Ip.of_string "0.0.0.0") 0 in
    ["client_name", name_value; "client_addr", client_addr_value;]
  | Some (ip, port) ->
      let client_addr_value = addr_to_value ip port in
      let list = [
          "client_name", name_value;
          "client_addr", client_addr_value;
        (*"client_md4", md4_to_value c.md4  <--- not used *)
        ] 
      in  
      list )

let value_to_client is_friend assocs =
  let get_value name conv = conv (List.assoc name assocs) in
  let name = get_value "client_name" value_to_string in
  let ip,port =
    (* we always slsk-resolve client name to ip and port, so recovering
      them from config is not really that critical, name is enough *)
    try get_value "client_addr" value_to_addr
    with e ->
      lprintf_nl "Warning: defaulting to 0.0.0.0:0 friend IP while loading from config. Friend=%s, reason=\"%s\""
        name (Printexc2.to_string e);
      (Ip.of_string "0.0.0.0", 0)
  in
(* Not used in slsk, but seems optional for friends.ini
  let md4 = get_value "client_md4" value_to_md4 in *)
  let c = new_client name in
  c.client_addr <- Some (ip, port);
  (* TODO below line could call client_browse; said that, it
     is commented out in DC, not in Donkey; create a switch option?
  *)
  if is_friend then friend_add (as_client c.client_client);
  c

let client_of_user user =
  let c = new_client user.user_nick in
  c

let value_to_file file_size file_state user group assocs =
  (* build slsk file from assocs, initialize also its file_impl part, e.g. fd,
     except the values initialized by caller: age, release, state,
     best_file_name, filenames, priority 
  *)

  let get_value name conv = conv (List.assoc name assocs) in

  (* create file and complete file_impl loaded values *)
  let file_md4 = get_value "file_md4" value_to_string in
  let file_filename = get_value "file_filename" value_to_string in
  let file_temp = Filename.concat !!temp_directory
      (Printf.sprintf "SLSK-%s" file_md4) in
  if not (Sys.file_exists file_temp)
  then lprintf_nl "Warning: temp file not found, re-creating empty one. Temp_file=%s"
                   file_temp;
  let current_size =
    try
      Unix32.getsize file_temp
    with e -> Int64.zero
  in
  let fd = Unix32.create_rw file_temp in

  let file_downloaded = get_value "file_downloaded" value_to_int64 in

  let file_assocs_client_orig_filepath =
    (try
      get_value "file_assocs_client_orig_filepath" (
        value_to_list (
          value_to_tuple2 (
            fun (client_name,orig_filepath) ->
              (value_to_string client_name, value_to_string orig_filepath)
          )
        )
      )
     with e ->
       lprintf_nl "Error: could not load file field from config. Field=file_assocs_client_orig_filepath, reason=\"%s\""
                   (Printexc2.to_string e);
       failwith "Error loading file field file_assocs_client_orig_filepath: %s"
                 (Printexc2.to_string e)
    )
  in

  let add_files_sources file file_filename =
    (try
      ignore (get_value "file_sources" (value_to_list (fun v -> 
        let name = value_to_string v in
        if name <> empty_string then begin
          let user = new_user name in
          let orig_filepath =
            try
              List.assoc name file.file_assocs_client_orig_filepath
            with e ->
              failwith (Printf.sprintf "%s exception while extracting an orig_filepath using peer name from file.file_assocs_client_orig_filepath in value_to_file. File=\"%s\""
                       (Printexc2.to_string e)
                       (file_best_name (as_file file.file_file)))
          in
          ignore (add_file_client file user orig_filepath);
        end 
      )))
    with e -> 
      lprintf_nl "Error: could not load file field from config. Field=file_sources, reason=\"%s\""
                  (Printexc2.to_string e);
      failwith (Printf.sprintf "Error loading file field file_sources: %s"
                                (Printexc2.to_string e))
    )
  in

  let client_name =
    (* since files_by_key key is (client,filepath,size), there
       should only be one element in the list List.hd acts on below *)
    match List.hd file_assocs_client_orig_filepath with
    | (client_name,orig_filepath) -> client_name
  in
      
  let orig_filepath =
      ( let found = ref "" in
        List.iter (fun (stored_client_name,stored_orig_filepath) ->
          if stored_client_name = client_name then found := stored_orig_filepath
        ) file_assocs_client_orig_filepath;
        !found
      )
  in
 
  let file =
    new_file (Md4.of_string file_md4) client_name orig_filepath file_size user group
  in
  (* TODO is this correct even when using swarming? *)
  file.file_file.impl_file_downloaded <- current_size;
  file.file_assocs_client_orig_filepath <- file_assocs_client_orig_filepath;

  (match file.file_swarmer with
     None -> ()
   | Some swarmer ->
     (* Taken from ed2k *)
     CommonSwarming.value_to_frontend swarmer assocs;
  );

  let size_downloaded_match_in_file_and_config = current_size = file_downloaded
  in
  (*new_file already gets current size and compare with passed total, marking dled if=*)
  let size_total_match_downloaded =
    (SlskGlobals.file_state file) = FileDownloaded
  in

  let given_file_st_downoloaded_or_shared =
    match file_state with
    | FileDownloaded  | FileShared  -> true
    | _ -> false
  in
  let given_file_st_paused_queued_or_aborted =
    match file_state with
    | FilePaused | FileQueued | FileAborted _ -> true
    | _ -> false
  in
  let given_file_st_cancelled             =
      match file_state with FileCancelled                 -> true | _ -> false
  in
  let given_file_st_downloading_or_new    =
      match file_state with FileDownloading | FileNew     -> true | _ -> false
  in

  if not size_downloaded_match_in_file_and_config then begin
    lprintf_nl "Warning: real file size differs from loaded one from config; keep going with real one. File=\"%s\", size=%Ld, config_size=%Ld"
    file_filename current_size file_downloaded
  end;

  if given_file_st_cancelled then
    lprintf_nl "Warning: discarding file state loaded from config. File=%s, state=%s, temp_path=%s"
               file_filename (string_of_state file_state) file_temp
  else begin
    if size_total_match_downloaded then begin
      if not given_file_st_downoloaded_or_shared then
         lprintf_nl "Warning: discarding file state loaded from config since file is completed. File=%s, state=%s, config_state=%s"
                     file_filename
                     (string_of_state (SlskGlobals.file_state file))
                     (string_of_state file_state)
         (* FileDownloaded means
            - new_file has found given total size equals current size
              in storage, so file is in done_files
            - CommonDownloads.file_complete run, so file is in done_files
            ...in both cases, DriverMain.ten_seconds_timer will process
               for commit and share auto, so if file_state was FileShared,
               this covers that also since soon will be marked as such
               but that seems an unlikely case since by that time tmp file
               would no longer exist *)
    end;
    if not size_total_match_downloaded then begin
       if given_file_st_paused_queued_or_aborted ||
          given_file_st_downloading_or_new 
       then begin
         set_file_state (as_file file.file_file) file_state;
         try
           add_files_sources file file_filename
         with e -> lprintf_nl "%s" (Printexc2.to_string e)
       end
    end
  end;
  as_file file.file_file

  
let file_to_value file =
  (* build slsk file assocs;
     these common ones are already built from caller:
     network, size, priority, state, filename,
     filenames, age, release, owner, group *)
  try
    let assocs =
    [
      "file_md4", string_to_value (Md4.to_string file.file_id);
      "file_downloaded", int64_to_value (file_downloaded file);
      "file_sources", 
      list_to_value (fun c ->
        string_to_value c.client_name
      ) file.file_clients;
      "file_assocs_client_orig_filepath", list_to_value (fun assoc ->
        tuple2_to_value ( fun (c_name_val, orig_filepath_val) -> 
          ( string_to_value c_name_val, string_to_value orig_filepath_val )
        ) assoc
      ) file.file_assocs_client_orig_filepath;
    ]
    in
    let assocs =
      match file.file_swarmer with
      | None -> assocs
      | Some swarmer ->
        CommonSwarming.frontend_to_value swarmer assocs
        (* ...this one seems to set:
           file_mtime, file_downloaded, file_primary, file_swarmer,
           file_chunks, file_all_chunks, file_present_chunks, file_chunk_sizes,
           file_chunks_age, file_downloaded_random, file_disk_allocation_bitmap
        *)
    in
    assocs
  with
    e ->
      lprintf_file_nl (as_file file.file_file) "exception %s in file_to_value"
        (Printexc2.to_string e); raise e

 
let _ =
  network.op_network_search <- (fun q buf ->
      
(* Shouldn't we filter searches for other things than mp3s ? *)
(* Shouldn't we also prevent searches if we don't have a correct IP
  address, since the replies won't probably get in ? *)
      
      next_token =:= !!next_token + 1;
      let query = q.search_query in
      let words = ref [] in
      let rec iter q =
        match q with
        | QOr (q1,q2) 
        | QAnd (q1, q2) -> iter q1; iter q2
        | QAndNot (q1,q2) -> iter q1 
        | QHasWord w -> words := w :: !words
        | QHasField(field, w) ->
            begin
              match field with
(*            "type" -> () *)
              | _ -> words := w :: !words
            end
        | _ ->
            ()
      in
      iter query;
      lprintf_nl "New search added. Id=%d" !!next_token;
      SlskGlobals.searches := (!!next_token, q) :: !SlskGlobals.searches;
      let words = sanitize (String2.unsplit !words ' ') in

      lprintf_nl "Search computed. Words=\"%s\"" words;
      let msg = C2S.FileSearchReq {
          C2S.FileSearch.words = words;
          C2S.FileSearch.id = !!next_token;
        } in
      List.iter (fun s ->
          do_if_connected s.server_sock (fun sock ->
              let server_name_ip_port = Printf.sprintf "\"%s\" (%s:%d)"
                 s.server_name (Ip.string_of_addr s.server_addr) s.server_port
              in
              lprintf_nl "Sending search. Server=%s" server_name_ip_port;
              server_send sock msg; 
              s.server_search <- Some q; 
              Printf.bprintf buf "Sending search to %s\n" server_name_ip_port)
      ) !connected_servers
  );

  network.op_network_forget_search <- (fun s -> ())
  
    
let _ =
  let module P = GuiTypes in
  server_ops.op_server_connect <- SlskServers.connect_server;
  server_ops.op_server_disconnect <- (fun s ->
      SlskServers.disconnect_server s Closed_by_user
  );

  server_ops.op_server_query_users <- (fun s ->
    (* match s.server_sock with None -> ()
       | Some sock -> server_send sock (???)
         ...server sends PrivilegedUsers after login, not only returns
         no others, it can not be queried interactivelly, so:
    *)
    ()
  );

  server_ops.op_server_users <- (fun s ->
    (* we could store the PrivilegedUsers reported at login
       into a server field and report here those even if only a subset;
       until then I implement returning just me *)
    List2.tail_map (fun u ->
      as_user u.user_user
    ) [new_user (local_login ());]
  );

  server_ops.op_server_info <- (fun s ->
      { (impl_server_info s.server_server) with
        P.server_num = (server_num s);
        P.server_network = network.network_num;
        P.server_addr = s.server_addr;
        P.server_port = s.server_port;
        P.server_banner = s.server_info;
        P.server_nusers = s.server_nusers;
        P.server_state = server_state s;
        P.server_name = s.server_name;
        P.server_description = s.server_info;
        P.server_preferred = false;
      }
    (* TODO try to add more from the missing ones if possible, e.g.
    mutable server_realport : int;
    mutable server_country_code : int option;
    mutable server_score : int;
    mutable server_tags : CommonTypes.tag list;
    mutable server_nfiles : int64;
    mutable server_users : int list option;
    mutable server_master : bool;
    mutable server_version : string;
    mutable server_max_users : int64;
    mutable server_soft_limit : int64;
    mutable server_hard_limit : int64;
    mutable server_lowid_users : int64;
    mutable server_ping : int;
    mutable server_published_files : int;
    mutable server_features : string option;
    *)

  )

    
let _ = 
  let module P = GuiTypes in
  user_ops.op_user_info <- (fun user ->
      {
        P.user_num = user.user_user.impl_user_num;
        P.user_md4 = Md4.null;
        P.user_name = user.user_nick;
        P.user_ip = Ip.null;
        P.user_port = 0;
        P.user_tags = [];
        P.user_server = 0;
      });
  user_ops.op_user_remove <- (fun user -> ())

module C = CommonTypes
  
let _ =
  network.op_network_ports           <- (fun _ ->
    [!!slsk_port, "client_port TCP"]
  );
  network.op_network_porttest_start  <- (fun _ ->
    CommonInteractive.run_porttest ~tcp:!!slsk_port porttest_result
  );
  network.op_network_porttest_result <- (fun _ ->
    match !porttest_result with
    | PorttestResult (time, s) -> PorttestResult (time, (String2.dehtmlize s))
    | _ -> !porttest_result
  );
  network.op_network_recover_temp    <- (fun s -> ());
  network.op_network_download        <- (fun r user group ->
    download r user group
  );
  network.op_network_share <- (fun fullname codedname size ->
    if !verbose
    then lprintf_nl "Shared file registered. Codedname=\"%s\", fullname=\"%s\", size=%Ld bytes"
                     codedname fullname size;
    (* Codedname, e.g. "shared1/band_album/band_song.mp3", is the search key *)
    let sh = CommonUploads.add_shared fullname codedname size
    in
    match sh.shared_impl.impl_shared_file with
    | None -> ()
    | Some f -> (as_file_impl f).impl_file_val.file_shared <- Some sh
  )

let _ =

  (* Below is called from CommonComplexOptions.FileOption.file_to_value,
     so we append here slsk file specific values
     to the file_impl ones serializes *)
  file_ops.op_file_to_option        <- file_to_value;

  (* Below is called from CommonComplexOptions.FileOption.value_to_file,
     so it can get the slsk file associated to the file_impl it creates
  *)
  network.op_network_file_of_option <- value_to_file;

  (*
  file_ops.op_file_save_as <- (fun file new_name  ->
      match file_state file with
        FileDownloaded | FileShared ->
          SlskClients.save_file_as file new_name
      | _ -> ()
);
  *)
  file_ops.op_file_all_sources <- (fun file ->
      List2.tail_map (fun c -> as_client c.client_client)
      file.file_clients
  );
  file_ops.op_file_active_sources <- (fun file ->
    let active_clients = (List.filter ( fun c -> 
      match client_state c with
      | Connected_downloading _ -> false
      | _ -> true
    ) file.file_clients)
    in
    List2.tail_map (
      fun c -> as_client c.client_client
    ) active_clients
  );
  (* TODO could I use the two above to fill in op_file_info
     P.file_sources and P.file_active_sources bits ? test it *)

  file_ops.op_file_commit <- (fun file new_name ->
    (* Called by CommonInteractive.file_commit
       after setting FileDownloaded and moving file to incoming/ dir
       under its new name, but before calling add_share
       and setting FileShared state.
       I don't see anything to do here for the slsk net *)
    ()
  );

  file_ops.op_file_cancel <- (fun file ->
    (* Called by CommonInteractive.file_cancel after calling
       update_file_state file.file_file FileCancelled
       and before calling Unix32.remove fd,
       that calls Sys.remove to completely delete the file;
       current state must be different of FileCancelled for all that to happen.
    *)
    c_deactivate_download file;
    c_deregister_download file;
    (* Finally, remove file from files_by_key *)
    remove_file_from_hashtbl file
  );

  file_ops.op_file_pause  <- (fun file ->
    (* Called by FileCommon.file_pause after calling update_file_state
       file.file_file FilePaused already
       and if current state is FileDownloading or FileQueued.
    *)
    c_deactivate_download file;
  );

  file_ops.op_file_resume <- (fun file ->
    (* Called by FileCommon.file_resume after calling update_file_state
       file.file_file FileDownloading already
       and if current state is FileQueued, FilePaused or FileAborted.
       I don't see any other way of resuming than re-request to all
       peers contributing *)
    set_file_state (as_file file.file_file) FileDownloading;
    SlskServers.ask_for_file file;
  );

  file_ops.op_file_shared <- (fun file ->
      match file.file_shared with
        None -> None
      | Some sh -> Some (as_shared sh.shared_impl)
  );

  let module P = GuiTypes in
  file_ops.op_file_info <- (fun file ->
      let chunks_last_seen = match file.file_swarmer with
        | None -> [| last_time () |]
        | Some swarmer -> CommonSwarming.compute_last_seen swarmer
      in
      let file_chunks =
                (match file.file_swarmer with
                | None -> None
                | Some swarmer ->
                  Some (CommonSwarming.chunks_verified_bitmap swarmer))
      in
      let file_chunk_size =
                (match file.file_swarmer with
                 | None -> None
                 | Some t ->
                   Some (List.map
                          (fun t ->
                             t.CommonSwarming.t_chunk_size
                          )
                          t.CommonSwarming.t_s.CommonSwarming.s_networks
                        )
                )
      in
      let file_availability =
              [ network.network_num,
                (match file.file_swarmer with
                  | None -> ""
                  | Some swarmer -> CommonSwarming.chunks_availability swarmer)
              ]
      in
      let file_sources_opt =
        try 
          Some (List.map (fun c ->
              client_num c
            ) (file_all_sources (as_file file.file_file))
          )
        with _ -> None
      in

      { (impl_file_info file.file_file) with
        P.file_fields = P.Fields_file_info.all;
        P.file_comment = file_comment (as_file file.file_file);
        P.file_name = file_best_name (as_file file.file_file);
        P.file_names = file.file_file.impl_file_filenames;
        P.file_num = (file_num file);
        P.file_network = network.network_num;
        P.file_md4 = file.file_id;
        P.file_size = file_size file;
        P.file_downloaded = file_downloaded file;
        P.file_state = file_state file;
        P.file_download_rate = file_download_rate file.file_file;
        P.file_format = FormatNotComputed 0;
        P.file_release = file_release (as_file file.file_file);
        P.file_magic = file_magic (as_file file.file_file);
        P.file_availability = file_availability; (*[network.network_num,"0"];*)
        P.file_chunks = file_chunks; (*None*)
        P.file_chunks_age = chunks_last_seen;
        P.file_chunk_size = file_chunk_size; (*int64 list option;*)
        P.file_age = file_age file;
        P.file_last_seen = BasicSocket.last_time ();
        P.file_priority = file_priority (as_file file.file_file);
        P.file_all_sources =
          List.length (file_all_sources (as_file file.file_file));
        P.file_active_sources =
          List.length (file_active_sources (as_file file.file_file));
        P.file_sources = file_sources_opt;
        P.file_user =
          (file_owner (as_file file.file_file)).user_name;
        P.file_group =
          match (file_group (as_file file.file_file)) with
          | Some g -> g.group_name
          | _ -> ""
        ;
      }    
  ) 
 
let _ =
  user_ops.op_user_browse_files <- (fun user ->
      lprintf_nl "Browse from user %s" user.user_nick;
      let c = client_of_user user in
      (* This will end calling actual op_client_browse *)
      contact_add (as_client c.client_client)
  );
  user_ops.op_user_set_friend <- (fun user ->
      let c = client_of_user user in
      friend_add (as_client c.client_client)
  )
  
  
let _ =
  let module P = GuiTypes in
  client_ops.op_client_info <- (fun c ->
      let filename_opt = client_filename_up_opt c in
      let location_kind = client_location_kind c in
      let client_files_queue = client_files_queue c in

      { (impl_client_info c.client_client) with
        P.client_network = network.network_num;
        P.client_kind = location_kind;
        P.client_state = CommonClient.client_state (as_client c.client_client);
        P.client_type = client_type c;
        P.client_name = c.client_name;
        P.client_num = (client_num (as_client c.client_client));
        P.client_connect_time = last_time ();
        P.client_upload = filename_opt;
        P.client_session_uploaded = c.client_session_uploaded;
        P.client_session_downloaded = c.client_session_downloaded;
        P.client_total_downloaded = c.client_total_downloaded;
        P.client_total_uploaded = c.client_total_uploaded;
        P.client_country_code = c.client_country_code;
        P.client_file_queue = client_files_queue;
      }
  );

  client_ops.op_client_print_info <- (fun c o ->
      let buf = o.conn_buf in

      let get_ips_cc_cn c =
        try
          check_client_country_code c;
          match c.client_addr with
          | Some (ip,port) ->
            let cc,cn = Geoip.get_country_code_name c.client_country_code in
            (Printf.sprintf "%s:%d" (Ip.to_string ip) port),cc,cn
          | None ->
            let cc,cn = Geoip.unknown_country in
            (match c.client_peer_sock with
             |Connection sock -> (Ip.to_string (TcpBufferedSocket.peer_ip sock))
             |_ -> Printf.sprintf "%s:%d" (Ip.to_string Ip.null) 0
            ),cc,cn
        with _ -> ("X","??","Country Error")
      in
      let socket_addr_string,cc,cn = get_ips_cc_cn c in
      let location_kind = match (client_location_kind c) with
          Known_location _ -> "direct"
        | Indirect_location _-> "indirect"
      in
      let client_state =
        string_of_connection_state
          (CommonClient.client_state (as_client c.client_client));
      in
      let filename_up = match (client_filename_up_opt c) with
                        | Some filename->filename
                        |_-> ""
      in
      let client_shares_queue = List.map (fun (sh,_) ->
        let sh = (as_shared sh.shared_impl) in
        Printf.sprintf "     {name: \"%s\", size: %Ld},"
                        (shared_codedname sh) (shared_size sh)
      ) (client_shares_queue c) |> String.concat "\n"
      in
      let client_tags = (client_type_tags_to_str c) |> String.concat "\n"
      in
      let client_downloads = List.map (
          fun (client_name,orig_filepath,size,best_name,id,state) ->
            Printf.sprintf "     {name: \"%s\", size: %Ld, num: %d, state: \"%s\", orig_filepath: \"%s\"},"
                            best_name size id state orig_filepath
        ) (info_files_this_client_is_source c) |> String.concat "\n"
      in 
      (* TODO this yaml output might not fit well with the rest of mldonkey;
         fix *)
      Printf.bprintf buf "Client:\n";
      Printf.bprintf buf " identification:\n";
      Printf.bprintf buf "   name: %s\n" c.client_name;
      Printf.bprintf buf "   num: %d\n"
                          (client_num (as_client c.client_client));
      Printf.bprintf buf "   network:\n";
      Printf.bprintf buf "     network_name: %s\n" network.network_name;
      Printf.bprintf buf "     network_num: %d\n" network.network_num;
      Printf.bprintf buf "   socket_addr: %s\n" socket_addr_string;
      Printf.bprintf buf "   cc: %s\n" cc;
      Printf.bprintf buf "   cn: %s\n" cn;
      Printf.bprintf buf " state:\n";
      Printf.bprintf buf "   state: %s\n" client_state;
      Printf.bprintf buf "   state_peer_sock: %s\n"
                          (peer_sock_state_to_str c.client_peer_sock);
      Printf.bprintf buf "   socket_is_conn: %s\n"
                          (match c.client_peer_sock with
                           | Connection sock ->
                             if TcpBufferedSocket.closed sock
                             then Printf.sprintf "error:%s"
                               (string_of_reason (TcpBufferedSocket.error sock))
                             else "ok"
                           | _-> "n/a");
      Printf.bprintf buf "   state_p_init: %s\n"
                          (p_init_state_to_str c.client_p_init);
      Printf.bprintf buf "   init_msgs_id: %s\n" (init_msgs_id_to_str c);
      Printf.bprintf buf "   nservers_trying_init: %s\n"
                          (match c.client_nservers_trying_init with
                           | (working,total) ->
                             Printf.sprintf "%d/%d" working total);
      Printf.bprintf buf "   location: %s\n" location_kind;
      Printf.bprintf buf "   tags: [%s]\n" client_tags;
      Printf.bprintf buf "   connect_time: %d\n" (last_time ());
      Printf.bprintf buf "   server_of_last_priv_msg: %s\n"
                          (match c.server_of_last_priv_msg with
                           | None -> "undef"
                           | Some s -> s.server_name);
      Printf.bprintf buf " upload:\n";
      Printf.bprintf buf "   upload_state: %s\n"
                          (slsk_upload_state_to_str c.client_up_state);
      Printf.bprintf buf "   upload_file: %s\n" filename_up;
      Printf.bprintf buf "   upload_queue: [\n%s   ]\n" client_shares_queue;
      Printf.bprintf buf "   upload_pos: %Ld\n" c.client_up_pos;
      Printf.bprintf buf "   upload_endpos: %Ld\n" c.client_up_endpos;
      Printf.bprintf buf "   upload_rate: %Ld\n" c.client_up_rate.rate;
      Printf.bprintf buf "   upload_timeout_enabler: %b\n"
                          !(c.client_up_timeout_enabler);
      Printf.bprintf buf " download:\n";
      Printf.bprintf buf "   source_of: [\n%s   ]\n" client_downloads;
      Printf.bprintf buf " tx_stats:\n";
      Printf.bprintf buf "   session_uploaded: %Ld\n" c.client_session_uploaded;
      Printf.bprintf buf "   session_downloaded: %Ld\n"
                          c.client_session_downloaded;
      Printf.bprintf buf "   total_uploaded: %Ld\n" c.client_total_uploaded;
      Printf.bprintf buf "   total_downloaded: %Ld\n" c.client_total_downloaded;
  );

  client_ops.op_client_browse <- (fun c immediate ->
      lprintf_nl "Browse client %s requested" c.client_name;
      SlskClients.p_connect_anyhow c [C2C.GetSharedFileListReq]
  );

  client_ops.op_client_can_upload <- (fun c nbytes ->
    SlskClients.slsk_upload c nbytes
  );

  client_ops.op_client_enter_upload_queue <- (fun c ->
      if !verbose_upload then
        lprintf_nl "Queuing client for uploading to. Client=\"%s\""
                    (clients_username c);
      ready_for_upload (as_client c.client_client)
  );

  client_ops.op_client_files <- (fun c ->
    lprintf_nl "Client files %s requested" c.client_name;
    match c.client_all_files with
    | None -> []
    | Some dir_result_list -> dir_result_list
  );

  (* Helps saving/loading slsks friends in friends.ini; called from
     CommonComplexOptions.ClientOption.client_to_value / value_to_client
     and takes from / stores into CommomComplexOptions.friends list *)
  client_ops.op_client_to_option <- client_to_value;
  network.op_network_client_of_option <- (fun is_friend c ->
    as_client (value_to_client is_friend c).client_client
  );

  client_ops.op_client_connect <- (fun c ->
      match c.client_peer_sock with
        NoConnection ->
        if !verbose_msg_clients
        then lprintf_nl "Connecting client interactively. Client=\"%s\""
                         c.client_name;
        p_connect_anyhow c []
      | _ -> ()
  );

  client_ops.op_client_disconnect <- (fun c ->
      let log =
        Printf.sprintf "Disconnecting client interactively. Client=\"%s\", from_state="
                        c.client_name
      in
      match c.client_peer_sock with
      | NoConnection ->
        if !verbose_msg_clients then lprintf_nl "%s" (log ^ "NoConnection...");
        set_client_as_disconn c Closed_by_user;
        client_must_update (as_client c.client_client);
        if !verbose_msg_clients then lprintf_nl "...done."
      | ConnectionWaiting ctoken ->
        TcpBufferedSocket.cancel_token ctoken;
        if !verbose_msg_clients then lprintf_nl "%s"
          (log ^ "ConnectionWaiting...");
        set_client_as_disconn c Closed_by_user;
        client_must_update (as_client c.client_client);
        if !verbose_msg_clients then lprintf_nl "...done."
      | Connection _ ->
        if !verbose_msg_clients then lprintf_nl "%s" log;
        disconnect_p c Closed_by_user;
        if !verbose_msg_clients then lprintf_nl "...done."
  );

  client_ops.op_client_clear_files <- (fun c ->
      c.client_all_files <- None;
  );

  client_ops.op_client_say <- (fun c chat_msg ->
    let send_chat_msg_via_random_server () =
      let shuffle lst =
        let nlst = List.map (fun c -> (Random.bits (), c)) lst in
        let sonlst = List.sort compare nlst in
        List.map snd sonlst
      in
      let servers =
        List.filter (fun s ->
          match s.server_sock with Connection sock -> true | _ -> false
        ) (shuffle !connected_servers)
      in
      if (List.length servers) <> 0 then begin
          let server = (List.hd servers) in
          if !verbose_msg_servers
          then lprintf_nl "Sending private message to peer. Client=\"%s\", message=\"%s\", server=%s"
               c.client_name chat_msg server.server_name;
          let server_sock =
            match server.server_sock with Connection sock -> sock
          in
          server_send server_sock (
            C2S.MessageUserReq { username=c.client_name; message=chat_msg;}
          );
      end else begin
        if !verbose_msg_servers
        then lprintf_nl "Sending private chat message failed: no connected server available. Client=\"%s\", message=\"%s\""
                        c.client_name chat_msg
      end
    in
    match c.server_of_last_priv_msg with
    | None ->
      send_chat_msg_via_random_server ()
    | Some server ->
      (match server.server_sock with
      | Connection server_sock ->
        if !verbose_msg_servers
        then lprintf_nl "Sending private message to peer. Client=\"%s\", message=\"%s\", reused_server=%s"
             c.client_name chat_msg server.server_name;
        server_send server_sock (
          C2S.MessageUserReq { username=c.client_name; message=chat_msg;}
        );
      | _ ->
        send_chat_msg_via_random_server ()
      )
  )

let _ =
  let module P = GuiTypes in
  room_ops.op_room_info <- (fun s ->
      {
        P.room_num = s.room_room.impl_room_num;
        P.room_network = network.network_num;
        P.room_name = s.room_name;
        P.room_state = s.room_room.impl_room_state;
        P.room_users = List2.tail_map (fun u -> 
            u.user_user.impl_user_num
        ) s.room_users;
        P.room_messages = [];
        P.room_nusers = s.room_nusers;
      }
  );
  room_ops.op_room_messages <- (fun s age ->
      extract_messages s.room_messages age
  );
  room_ops.op_room_send_message <- (fun room m ->
      let msg =
        match m with
          PublicMessage (0,m) ->
            C2S.SayChatroomReq (room.room_name, m)
        | _ -> assert false
      in
      List.iter (fun s ->
          do_if_connected s.server_sock (fun sock ->
              server_send sock msg)) !connected_servers  
  );
  room_ops.op_room_name <- (fun s -> s.room_name);
  room_ops.op_room_resume <- (fun r ->
      set_room_state r RoomOpened;
      List.iter (fun s ->
          do_if_connected s.server_sock (fun sock ->
              server_send sock (C2S.JoinRoomReq r.room_name))
      ) !connected_servers
  );
  room_ops.op_room_close <- (fun r ->
      set_room_state r RoomPaused;
      List.iter (fun s ->
          do_if_connected s.server_sock (fun sock ->
              server_send sock (C2S.LeaveRoomReq r.room_name))
      ) !connected_servers
      
  );
    network.op_network_connected <- (fun _ ->
      !connected_servers <> []
  );
  room_ops.op_room_users <- (fun room ->
      let list = ref [] in
      List.iter (fun u ->
          list := (as_user u.user_user) :: !list
      ) room.room_users;
      !list
  )
