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
open Int64ops
open CommonDownloads.Basic
open CommonInteractive
open SlskComplexOptions
open CommonOptions
open BasicSocket
open TcpBufferedSocket
open CommonSearch
open SlskProtocol
open CommonResult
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
open SlskProtocol

let requests = ref 0  

(* These helps async tasks to point to a list of pending msgs
   to send right after init, and that we can modify easily if necessary.
   See add_async_task calls later.
   This list could just form part of the client record, but that
   would require to declare SlskProtocol.C2C.t in SlskTypes.client,
   while compiler sees 1st after 2nd; I keep dependencies simple and just
   create it here a global symbl ref, pending_init_msgs_by_id list: *)
(*let pending_init_msgs_by_id :
    ((string*int), SlskProtocol.C2C.t list) list ref = ref []*)
let pending_init_msgs_by_id = ref []
let pending_init_msgs_idx = ref 0
let next_pending_init_msgs_idx () =
    pending_init_msgs_idx := !pending_init_msgs_idx + 1;
    !pending_init_msgs_idx
let get_pending_init_msgs id      =
    match (List.assoc_opt id !pending_init_msgs_by_id) with
    | None -> []
    | Some init_msgs -> init_msgs
let add_pending_init_msgs id init_msgs =
    pending_init_msgs_by_id := [(id, init_msgs)] @ !pending_init_msgs_by_id;
    ()
let remove_pending_init_msgs id   =
    pending_init_msgs_by_id := List.remove_assoc id !pending_init_msgs_by_id;
    ()
let update_pending_init_msgs id init_msgs =
    remove_pending_init_msgs id;
    add_pending_init_msgs id init_msgs
let update_pending_init_msgs_append
      ?(lim:int=max_len_queued_init_msgs) id init_msgs =
  let rec tail lst count lim =
    match lst with
    | [] -> []
    | elem :: rest ->
      if lim = 0
      then lst else if lim = count+1 then rest else tail rest (count+1) lim
  in
  let init_msgs = get_pending_init_msgs id in
  match init_msgs with
  | [] -> ()
  | old_init_msgs ->
    let nall = (List.length old_init_msgs) + (List.length init_msgs) in
    let final_init_msgs =
      if nall <= lim
      then old_init_msgs
      else tail old_init_msgs 0 ( nall - lim )
    in
    update_pending_init_msgs id (final_init_msgs @ init_msgs)


let ok_conn_try c =
  (* gather pending messages and clean *)
  match c.client_init_msgs_id with
  | None -> []
  | Some ((id_name,id_idx), _, _) ->
    c.client_init_msgs_id <- None;
    let init_msgs = get_pending_init_msgs (id_name,id_idx) in
    remove_pending_init_msgs (id_name,id_idx);
    init_msgs

let ok_peer_init_try c =
  ok_conn_try c

let ok_connect_to_peer_try c =  
  ok_conn_try c
 
let ko_peer_init_try c =
  (* record that peer init try did not succeed,
     if connect to peer did not either, clean *)
  match c.client_init_msgs_id with
  | None -> ()
  | Some ((id_name,id_idx), peer_init_try_done, connect_to_peer_try_done) ->
    if connect_to_peer_try_done
    then begin
      c.client_init_msgs_id <- None;
      remove_pending_init_msgs (id_name,id_idx)
      end
    else c.client_init_msgs_id <-
      Some ((id_name,id_idx), true, connect_to_peer_try_done)

let ko_connect_to_peer_try c =  
  (* record that connect to peer did not succeed,
     if peer init try did not either, clean *)
  match c.client_init_msgs_id with
  | None -> ()
  | Some ((id_name,id_idx), peer_init_try_done, connect_to_peer_try_done) ->
    if peer_init_try_done
    then begin
      c.client_init_msgs_id <- None;
      remove_pending_init_msgs (id_name,id_idx)
      end
    else
      c.client_init_msgs_id <-
        Some ((id_name,id_idx), peer_init_try_done, true)

(* Clients to upload when they accept the our transfer request *)
let clients_to_upload : (string*client) list ref = ref []
let add_to_clients_to_upload c =
    match ( 
      List.find_opt
        (fun (_,c_iter) -> c_iter.client_name = c.client_name)
        !clients_to_upload
    ) with
    | None ->
      if !verbose_msg_clients
      then lprintf_nl "Added client to clients_to_upload queue(n=%d). Client=\"%s\""
           ((List.length !clients_to_upload)+1) c.client_name;
      (* TODO set a max list size? *)
      clients_to_upload := !clients_to_upload @ [(c.client_name,c)];
      c.client_up_timeout_enabler  := true
    | _ -> ()

let cancel_ctoken_if_connwait c =
    match c.client_peer_sock with
    ConnectionWaiting ctoken -> cancel_token ctoken | _ -> ()

let set_client_as_disconn c reason =
  c.client_peer_sock <- NoConnection;
  c.client_p_init <- None;
  if List.length c.client_down_actives <> 0
     && (match client_state c with Connected_downloading _ -> true | _ -> false)
  then ()
  else set_client_state c (NotConnected (reason,-1));
  client_must_update (as_client c.client_client)

let disconnect_p c reason =
  (* This func is set as sock closer
     after setting c.client_peer_sock to "Connection <sock>",
     so there is a client P sock to disconnect; additionally
     client state is changed (irrespect of if connected pierced or no)

     If a problem, set_closer is set instead to a lambda
     that closes given sock, and might change client state
     depending on the case.

     Note that P disconnections are independent of
     F connections and their disconnections;
     a client can P disconnect while some F connections remain active;
     if client needs to negotiate or reconnect F connections,
     it will just have to P connect first
  *)
  match c.client_peer_sock with
  | Connection sock ->
    let ip,port,_,_ = ip_port_from_sock sock in
    if !verbose_msg_clients
    then lprintf_nl "P disconnect. Client=\"%s\", reason=\"%s\", state_from=\"%s:%s\", sock=\"closed=%b address=%s:%s\", conn_tries=\"%s\""
         c.client_name
         (string_of_reason reason)
         (peer_sock_state_to_str c.client_peer_sock)
         (p_init_state_to_str c.client_p_init)
         (closed sock)
         ip port
         (init_msgs_id_to_str c);
    connection_failed c.client_connection_control;
    close sock reason;
    set_client_as_disconn c reason
  | _ -> (* should not happen if set_closer has set disconnect_p in the
            correct place, after c.client_peer_sock is set to Connected *)
    if !verbose_msg_clients
    then lprintf_nl "Warning: %s called for %s but not in Connection state"
         __FUNCTION__ c.client_name

let reset_client_upload c =
  if Fifo.empty c.client_up_requests then begin
    c.client_up_state <- UploadIdle;
    c.client_up_timeout_enabler := false
  end else begin
    c.client_up_state  <- UploadsQueued;
    c.client_up_timeout_enabler := true
  end;
  c.client_up_pos <- Int64.zero;
  c.client_up_endpos <- Int64.zero;
  match c.client_up_file with
  | Some file_ro ->
    Unix32.close (file_fd file_ro);
    c.client_up_file <- None
  | None -> ()
  (* n.b.: c.client_up_rate is not reset here, next client upload connection
           will do it, see in f_conn_ul_setup the call
           to rate_update_no_change *)

let disconnect_f_upload c sock reason =
    (* Nicotine+ seems to send an UploadFailed
       whenever F upload sock is disconnected,
       and downloader ignores it if complete; I could do the same:
    *)
    close sock reason;
    c.client_f_socks = List.filter (fun (_,_,sock_opt) ->
      (match sock_opt with
       | None -> true
       | Some stored_sock -> stored_sock != sock)
    ) c.client_f_socks;
    let warning () = 
        if !verbose_upload then
        lprintf_nl "Called %s but client already moved on from certain Uploading state: discarding reset of client upload bits since likely already happened (e.g. due to upload completion). Client\"%s\", reason=\"%s\", client_up_state=\"%s\", client_up_timeout_enabler=%b"
                   __FUNCTION__
                   c.client_name
                   (string_of_reason reason)
                   (slsk_upload_state_to_str c.client_up_state)
                   !(c.client_up_timeout_enabler)
    in
    (match c.client_up_state with
     | Uploading (_, _, peer_sh_name, stored_sock) -> 
       if sock == stored_sock
       then begin
         (* TODO mmm, I shold ensure this condition,
            e.g. runnning p_connect_anyhow instead,
            but that func is defined later *)
         (match c.client_peer_sock with
         | Connection p_sock ->
             if not (closed p_sock)
             then client_send p_sock (
               C2C.UploadFailedReq {filename=peer_sh_name}
             )
         | _ -> ()
         );
         set_client_has_a_slot (as_client c.client_client) NoSlot;
         reset_client_upload c
       end
      (* clearly if sock and stored_sock don't coincide,
         client upload state has already moved on *)
       else warning ()
                          
     | _ -> warning ()
    )
      
(*
let disconnect_f_download d =

... we can not define here that since d download
    is defined in the defined later "Download" sub module, see there.
*)

let rec extract_dirs parentdir shares dirs =
    (* Used for serving C2C.FolderContentsRequestReq and C2C.SharedFileListReq
       in client_to_client message handler, see later.

       It builds a tree of shared files where
       - if parentdir is the empty string, you get the behaviour for
         SharedFileList
       - if a (existing) parentdir path is passed, you pruned that down
         to FolderContents instead
    *)
    let module C2C = SlskProtocol.C2C in
    let sort_dirs dirs =
      List.sort
        (fun (d1:C2C.dir) (d2:C2C.dir) ->
           String.compare d1.dir_name d2.dir_name)
        dirs
    in
    let sort_files files =
      List.sort
        (fun (f1:C2C.file) (f2:C2C.file) ->
           String.compare f1.file_name f2.file_name)
        files
    in
    let filedata_from_share (sh:CommonUploads.shared_file) =
      let shinfo = CommonUploads.IndexedSharedFiles.get_result sh.shared_info in
      let file : C2C.file = {
        file_code = 1;
        file_name = sh.shared_codedname;
        file_size = shinfo.shared_size;
        file_format = (Filename.extension sh.shared_codedname);
        (* TODO, any common code to help filling this? CommonMultimedia? *)
        file_tags = [];
      } in file
    in
    let rec add_file_to_dir 
       parentdir (dirs:C2C.dir list) (file:C2C.file) (head_accum:C2C.dir list) =
      let is_child parent path =
        let contained = ref true in
        for i = 0 to ( (String.length parent) -1 )
        do if !contained && parent.[i] <> path.[i] then contained := false done;
        !contained
      in
      let file_dirname = Filename2.dirname file.file_name in
      if is_child parentdir file_dirname then begin
        match dirs with
          | [] ->
            (* different from search responses, we are supposed to send file names,
               in particular, basenamed *)
            let file_basenamed =
              { file with file_name = Filename2.basename file.file_name;}
            in
            let new_dir : C2C.dir =
              { dir_name = file_dirname; files = [file_basenamed] }
            in
            new_dir :: head_accum
          | { dir_name = dir_name; files = files } :: rest_dirs ->
            if dir_name = file_dirname
            then begin
                let file_basenamed =
                  { file with file_name = Filename2.basename file.file_name;}
                in
                let updated_dir : C2C.dir =
                  {dir_name = dir_name; files = sort_files (file_basenamed :: files)}
                in
                head_accum @ [ updated_dir ] @ rest_dirs
              end
            else add_file_to_dir
              parentdir rest_dirs file ( {dir_name = dir_name; files = files} :: head_accum )
      end else begin
        head_accum 
      end
    in
    match shares with
    | [] -> sort_dirs dirs
    | sh :: rest_shares ->
      let file = filedata_from_share sh in
      extract_dirs parentdir rest_shares (add_file_to_dir parentdir dirs file [])

let rec num_sh_dirs_files
    (named_tree:(string*CommonUploads.shared_tree))
    (linearized_siblings:((string*CommonUploads.shared_tree)list))
    (ndirs:int)
    (nfiles:int) =
  (* note: I only count dirs with files, so
     intermediate dirs (and leaf dirs with no files) are not counted *)
  let countdir (tree:CommonUploads.shared_tree) =
    if tree.shared_files = [] then 0 else 1
  in
  let tree = match named_tree with (_, tree) -> tree in
  (match tree.shared_dirs with
  | [] ->
    (* is leaf *)
    (match linearized_siblings with
    | [] ->
      (* is last leaf, return results *)
      ndirs + (countdir tree), nfiles + (List.length tree.shared_files)
    | sibling :: rest_siblings ->
      (* is not last leaf, continue walking linearized siblings *)
      num_sh_dirs_files
        sibling
        (rest_siblings)
        (ndirs + (countdir tree))
        (nfiles + (List.length tree.shared_files))
    )
  | subtree :: rest_subtrees ->
    (* not a leaf, has children subtrees;
       continue walking 1st children and linearize rest:
       linearize means to append rest of children to the previous
       known siblings accumulated from the whole tree walked until now *)
    num_sh_dirs_files
      subtree
      (rest_subtrees @ linearized_siblings)
      (ndirs + (countdir tree))
      (nfiles + (List.length tree.shared_files))
 )
 
let remove_file_from_hashtbl file =
  (* since files_by_key key is (client,filepath,size), there
     should only be one element in the list List.hd acts on below *)
  let client_name = (List.hd file.file_clients).client_name in
  let stored_orig_filepath = (file_orig_filepath_from_client client_name file) in
  let key =
    (client_name, stored_orig_filepath, (file_size file))
  in
  if Hashtbl.mem files_by_key key
  then Hashtbl.remove files_by_key key

module Download = CommonDownloads.Basic.Make(struct 

      (* TODO
         the problem with this functor is that the code it reuses
         does not seem to care about dl bandwith restriction
         max_hard_download_rate.

         For instance it does not call
         CommonUploads.queue_download_request f len
         ... that puts in a fifo the dl request and upload_download_timer,
         the same timer than for uploading, calls download_engine() to
         make the dl effective by calling the f function.
         ... well, not sure if that code is used nowadays or is another one,
         but this functor does not provide anything similar I think

         Note:
           FileDownloaded file state is already set inside the functor
           code when done
      *)

      type c = client
      type f = file
     
      let file file = as_file file.file_file
      let client client = as_client client.client_client        
      
      let disconnect_f_download d =
        if !verbose_msg_clients then
          lprintf_nl "Called %s from source peer" __FUNCTION__;

        (* Clean c.client_down_actives and c.client_f_socks
           and review client state *)
        let c = d.download_client in
        c.client_down_actives <- (List2.removeq d c.client_down_actives);
        (match d.download_sock with None -> () | Some sock ->
          c.client_f_socks = List.filter (fun (_,_,sock_opt) ->
            (match sock_opt with None -> true | Some stored_sock -> stored_sock != sock)
          ) c.client_f_socks; ()
        );

        match (client_state c) with
         | Connected_downloading n ->
           if (List.length c.client_down_actives) = 0
           then begin
             set_client_state c (Connected (-1));
             client_must_update (as_client c.client_client)
           end
         | _ -> ()

      (* This is called, see CommonDownloads.disconnect_download,
         right after close sock and before assigning None to
         d.dowload_sock, and so when disconnected during partial
         dl but also when all bytes have been tx *)
      let client_disconnected = disconnect_f_download
      
      let download_finished d =
        let file = d.download_file in
        (* Below we transition from SlskGlobals.current_files
           to SlskGlobals.old_files;
           these are slsk lists for downloading files and downloaded files.
           Independently, CommonComplexOptions.files and
           CommonComplexOptions.done_files have similar roles but common code
           timers and functions deal with them and slsk code just insert files
           in the first one, see SlskGlobals.new_file call to
           CommonInteractive.file_add
           Note that DriverMain.ten_second_timer (or interactively)
           calls CommonInteractive.file_commit for any
           file listed in CommonComplexOptions.done_files.
           Download functor does the moving to done_files internally
           via calling CommonInteractive.file_completed
           So file_commit is called around or after this func, and it
           is this file_commit also what calls CommonShare.new_shared,
           that runs CommonUploads.add_shared to index new founds; hence,
           no much to do here regarding generating
           the new shared after download. So:
        *)
        if List.memq file !current_files then begin
            current_files := List2.removeq file !current_files;
            old_files =:= (file_best_name (as_file file.file_file), 
              file_size file) :: !!old_files;
            List.iter (fun c ->
                if List.mem_assoc file c.client_down_registered
                then c.client_down_registered <-
                  List.remove_assoc file c.client_down_registered
            ) file.file_clients;

            (* TODO c.client_{session,total}_downloaded not updated:
               this basic Download mod does not give support to
               update several records (client, file, ...) that accounts
               downloaded bytes.

               The exception is "add_file_downloaded file nbytes" to update
               f.file_impl.impl_file_downloaded that it calls, but nothing
               updates f.file_session_downloaded

               For client record and global stats, nothing is updated.

               So: even if not perfect, for now I do here,
                   after a whole file has been successfully downloaded:
               - update client and globals: I call SlskGlobals.count_download
               - update file: I increment f.file_session_downloaded
            *)
            count_download d.download_client (file_size file);
            file.file_session_downloaded <-
              file.file_session_downloaded ++ (file_size file);

            let file_impl = as_file file.file_file in
            let clients_and_orig_filepaths =
              List.fold_left (fun accum c ->
                Printf.sprintf "client=\"%s\", orig_filepath=\"%s\"; "
                                c.client_name
                                (file_orig_filepath_from_client c.client_name file)
              ) "" file.file_clients
            in
            let dl_completed_msg =
               (Printf.sprintf "Soulseek download finished. File=\"%s\", size=%Ld bytes, num=%d, temp_file=%s, sources=[%s]\n"
               (file_best_name file_impl)
               (file_size file)
               (file_num file)
               (file_disk_name file_impl)
               clients_and_orig_filepaths)
            in
            lprintf_nl "%s" dl_completed_msg;
            CommonEvent.add_event (Console_message_event
              (Printf.sprintf "\n%s %s" (log_time ()) dl_completed_msg)
            );
            

            (* This is to be able to re-download without a restart, if needed *)
            remove_file_from_hashtbl file

          end
        
    end)
  

type slsk_download_stage =
    (* file, orig_filepath *)
  | RegisteredOnly   of (file * string)
    (* file, token *)
  | Requested        of (file * int)
    (* file, download *)
  | ActiveDl         of (file * (file, client) download)
    (* file *)
  | OtherClients     of file
    (* basenamed orig_filepath, size *)
  | OldFilesOnly     of (string * int64)

let filename_to_dl_stage_for_client c orig_filepath =
  (* possible values returned:
     - None, means is nor an old file (already downloaded)
       neither a file we are downloading via passed client or other client
     - Some OldFilesOnly, means is an old file,
       not a currently being downloaded file via passed or other client
     - Some OtherClients, means it is not an old file
       but a current download, just not via passed client
       note: due to lack of hash id's, there could be a (same or different)
             old file with same basename, but new one in other client would
             be renamed when finished
     - Some RegisteredOnly, means it is not an old file but a current one via
       passed client
       note: due to lack of hash id's, there could be a (same or different)
             old file with same basename, but new one registered in passed
             client would be renamed when finished
     - Some Requested, like RegisterdOnly plus peer requested us to receive
       its data transfer
     - Some ActiveDl, like RegisteredOnly plus data is being transferred
  *)
  let registered =
    List.find_opt (fun (file,stored_orig_filepath) ->
      stored_orig_filepath = orig_filepath
    ) c.client_down_registered
  in
  let requested =
    List.find_opt (fun (_,file) ->
      try
        orig_filepath =
          List.assoc c.client_name file.file_assocs_client_orig_filepath
      with Not_found -> false
    ) c.client_down_requested
  in
  let active =
    List.find_opt (fun d ->
      try
        orig_filepath =
          List.assoc c.client_name d.download_file.file_assocs_client_orig_filepath
      with Not_found -> false
    ) c.client_down_actives
  in
  let current = (* like c.client_down_registered but for any client *)
    List.find_opt (fun file ->
      try
        orig_filepath =
          List.assoc c.client_name file.file_assocs_client_orig_filepath
      with Not_found -> false
    ) !current_files
  in
  let old =
    (* avoid old files masking new dl of same basenamed orig_filepath;
       this is a slsk limitation given the lack of hashes in resutls,
       and the lack of size in TransferRequests (push) from peer.
       So if registered, don't take any already dl file
       with same basenamed orig_filepath as the same and so in old;
       once downloaded it would be renamed auto.
    *)
    if (match registered with None -> true | _ -> false)
       || (match current with None -> true | _ -> false)
    then begin
      List.find_opt (fun (stored_filename,size) ->
        stored_filename = (Filename2.basename orig_filepath)
      ) !!old_files
    end else None
  in

  match old with
  | Some (filename,size) ->
    Some ( OldFilesOnly (filename,size) )
  | None -> 
    (match current with
    | None -> (* We are not downloading this from any peer, so: *)
      None
    | Some file ->
      (* We are downloading this from at least one peer, this one?: *)
      (match registered with
       | None ->
         (* Means only registered in other clients, not this one *)
         Some (OtherClients file)
       | Some (file, stored_filename) ->
         (match requested with
          | None ->
            (match active with
             | None ->  
               Some ( RegisteredOnly (file, stored_filename) )
             | Some d ->
               Some ( ActiveDl (d.download_file, d) )
            )
          | Some (stored_token, file) ->
            Some ( Requested (file, stored_token) )
         )
      )
    )

let rec filename_to_dl_stage c_list orig_filepath =
  (* - c_list could be [c], or Hashtbl2.to_list clients_by_name, ...
     - orig_filepath is result_orig_filepath, the
       result_orig_filepath stored in file.file_assocs_client_orig_filepath by client
  *)
  let in_current = ref None in
  match c_list with
  | [] -> 
    (match !in_current with
    | None ->
      raise Not_found
    | Some file ->
      if !verbose_download then
        lprintf_nl
          "Warning, download is registered in SlskGlobals.current_files but no passed client is associated to such download. File=\"%s\""
          orig_filepath;
      raise ( ExitWithFileAndFilename (file, orig_filepath) )
    )
  | c :: tail ->
    (match filename_to_dl_stage_for_client c orig_filepath with
    | None ->
      filename_to_dl_stage tail orig_filepath
    | Some OtherClients file ->
      in_current := Some file;
      filename_to_dl_stage tail orig_filepath
    | Some dl_stage -> c, Some dl_stage
    )

let dl_stage_to_file dl_stage_opt =
  (* Note: dl_stage_opt is gathered from a single client, so still
     the file could exist but not for the client used to get
     the passed dl_stage_opt *)
  match dl_stage_opt with
  | Some RegisteredOnly (file,_)
  | Some Requested (file,_)
  | Some ActiveDl (file,_)
  | Some OtherClients file ->
    Some file
  | _ ->
    (* means, then, it has been downloaded already
       or never has been downloaded *)
    None 

let dl_stage_to_file_except_otherclients dl_stage_opt =
    match dl_stage_opt with
    | Some OtherClients _ -> None
    | _ -> dl_stage_to_file dl_stage_opt

let c_deactivate_download file =
    (* We need to disconnect from all possible file clients
       from where we actively download;
       before, if found in client_down_requested,
       it means it is not yet active and we remove it from there *)
    List.iter (fun c ->
      List.iter ( fun (token, req_file) ->
        if req_file == file then
           c.client_down_requested <-
              List.remove_assoc token c.client_down_requested
      ) c.client_down_requested;
      List.iter (
        fun (d :
             (SlskTypes.file, SlskTypes.client) CommonDownloads.Basic.download
            ) ->
          if d.download_file == file
            (* below also calls client_disconnected that
               removes d from client_down_actives *)
          then Download.disconnect_download d Closed_by_user
      ) c.client_down_actives
    ) file.file_clients

let c_deregister_download file =
    (* we need to deregister from all possible file clients
       from where we actively download *)
    List.iter (fun c ->
      if List.mem_assoc file c.client_down_registered
      then c.client_down_registered <-
        List.remove_assoc file c.client_down_registered
    ) file.file_clients


let f_conn_ul_setup c sock offset =
    let clean_failure msg = 
        if !verbose_upload
        then lprintf_nl "%s" msg;
        (* how should I clean, for now I call disconnect_upload
           thinking that from all the things it does, no one is unwanted *)
        disconnect_f_upload c sock (Closed_for_error msg)
    in
    match c.client_up_state with
    | Uploading (_, sh, _, _) ->
      let sh_size = shared_size (as_shared sh.shared_impl) in
      let no_overload = offset < sh_size in
      if no_overload
      then
        if c.client_up_pos = Int64.minus_one
          (* TODO below could also be -1 for Soulseek NS: it fails to read
             the size of an incomplete download if more than 2 GB of the
             file has been downloaded, and the download is resumed.
             Support that with Int64.minus_one? warn about it?
          *)
        then
          if offset >= Int64.zero
          then begin
            c.client_up_pos <- offset;
            c.client_up_endpos <- sh_size;
            (* reset client_up_rate, fulfilling:
               note: aioslsk doc says: "[...] if a transfer
               was failed midway then resumed, only
               the speed of the resumed part is taken into
               account [...] might be client dependent" *)
            rate_update_no_change c.client_up_rate;
            (* set c.client_up_file, after that set
               client_impl.impl_client_upload even if the later, with
               same value, is used I see only in some ed2k printf *)
            let file_ro =
              new_upfile sh
                (Unix32.create_ro
                  (shared_fullname (as_shared sh.shared_impl)))
            in
            c.client_up_file <- (Some file_ro);
            set_client_upload
              (as_client c.client_client) (as_file file_ro.file_file);
            (* add_pending_slot needs c.client_up_file to have
               file_shared set, what new_upfile did *)
            CommonUploads.add_pending_slot (as_client c.client_client);
            client_enter_upload_queue (as_client c.client_client);
            (* TODO needed/commonUpload fail protect?
               have that Option?*)
            TcpBufferedSocket.set_wtimeout
              sock (float !!client_write_timeout);
          (*if !verbose_msg_clients then*)
            lprintf_nl "System queued upload. Client=\"%s\", shared=\"%s\", size=%Ld bytes, offset_from=%Ld"
                        c.client_name sh.shared_codedname sh_size offset
          end else
            clean_failure
              "Error. FileOffset received was not greater or equal 0"
        else
          clean_failure
            "Error. Received FileOffset but client_up_pos was not -1"
      else
        clean_failure
          (Printf.sprintf
             "Error. Client sent FileOffset greater or equal than shared file %s size"
             sh.shared_codedname)
    | _ ->
      clean_failure "Error. Not in Upoading state while receiving FileOffset"


let f_conn_dl_setup c sock token =
    (* prerequisite: caller checked c.client_down_requested
       does contain one for the given token *)
    let ip,port,_,_ = ip_port_from_sock sock in
    let ip_port = Printf.sprintf "%s:%s" ip port in
    (* TODO should there be a timer for removing client_down_requested
       elements never called after *)
    let f = List.assoc token c.client_down_requested in
    c.client_down_requested <- List.remove_assoc token c.client_down_requested;
    try
      (* new_download already reconfigures sock's set_closer,
         read/write bw controlers and read timeout;
         download_reader reconfigs min_read to 1, etc
         note: log showed that Writes to disk seems
               to start at 9220B chunck up to 65536B chunk *)
      let min_read = 1 in
      let d = Download.new_download sock c f min_read in
      c.client_down_actives <- c.client_down_actives @ [d];
      (* Below change of sock reader on the fly will work as long as the
         other side never sends any data after its
         PeerInit/PeerPierceFirewall and before receiving our
         C2C.FileOffsetReq msg below;
         since otherwise the out of sync sent data would be already in the
         socket buffer and tried to be processed with soulseek_handler reader
         until next TcpBufferedSocket.READ_DONE event would call
         new download_reader; depending on the content, and lenght,
         that could end being interpreted as an opcode + data etc before
         download_reader handles it...
         Note: passed reader already internally sets client state
               to Connected_downloading
      *)
      set_reader sock (Download.download_reader d);
      client_send
        ~if_insert_msg_len:false
        sock
        (C2C.FileOffsetReq {offset = d.download_pos});
      if !verbose_msg_clients
      then lprintf_nl "New download. Client_from=\"%s\" (%s), filename=\"%s\", offset=%Ld bytes, size=%Ld, token=%d"
                       c.client_name
                       ip_port
                       (file_best_name (as_file f.file_file))
                       d.download_pos
                       (file_size f)
                       token
    with e ->
      if !verbose_msg_clients
      then lprintf_nl "Error setting up client for established download connection. Client=\"%s\", reason=\"%s\""
                       c.client_name (Printexc2.to_string e)

let rec connect_upload c tx_token =
  match c.client_up_state with
  | UploadAccepted (accepted_token, sh, peer_sh_name) ->
    let ip_port = match c.client_peer_sock with
        | Connection sock ->
          let ip,port,_,_ = ip_port_from_sock sock in
          Printf.sprintf "%s:%s" ip port
        | _ -> ""
    in
    if !verbose_msg_clients
      then lprintf_nl "\"F\" connect peer try for upload. Client=\"%s\" (%s)"
           c.client_name ip_port;
    (match c.client_addr with
    | None ->
        if !verbose_msg_clients then
           lprintf_nl "Warning, discarded \"F\" connection try. Client=\"%s\", reason=\"no client address found even if this F connection was negotiated over a P connection\""
             c.client_name
    | Some (ip,port) ->
        let ctoken =
          add_pending_connection connection_manager (fun ctoken ->
            (match c.client_up_state with
            | UploadAccepted _ ->
              (try                                 
                if !verbose_msg_clients then
                lprintf_nl "\"F\" connecting after passed checks: client has IP set, client is in UploadAccepted state. Client=\"%s\""
                            c.client_name;
                connection_try c.client_connection_control; 
                let sock = connect ctoken
                    (Printf.sprintf "peer-init-F-%s-%s-%d"
                      c.client_name (Ip.to_string ip) port)
                    (Ip.to_inet_addr ip) port
                    (fun _ _ -> ())
                in
                c.client_up_state <-
                   (Uploading (accepted_token, sh, peer_sh_name, sock));
                (* Real value will be set after recv FileOffset n from peer *)
                c.client_up_pos <- Int64.minus_one;
                (* Below closer expects client_up_state be Uploading,
                   hence this set after that one*)
                set_closer
                  sock (fun sock reason -> disconnect_f_upload c sock reason);
                (* Good enough? *)
                set_rtimeout sock 30.;
                TcpBufferedSocket.set_read_controler sock download_control;
                TcpBufferedSocket.set_write_controler sock upload_control;
                (* 8 is the int64 offset expected *)
                let if_next_msg_len_given_by_parser_ref : int option ref =
                  ref (Some 8)
                in
                let allow_1byte_opcodes = false in
                let c_ref = ref (Some c) in
                TcpBufferedSocket.set_reader sock (
                  soulseek_handler_generic
                    if_next_msg_len_given_by_parser_ref
                    allow_1byte_opcodes 
                    (* below func seems enough as parser in the particular
                       case of FileOffset: op int is, in this case, the low bits
                       of the int64 size offset value since FileOffset
                       has no opcode in front but straight an int64
                       representing a size, so data are the high bits and we just
                       need to join both to get the offset *)
                    (fun if_next_msg_len_given_by_parser_ref
                       (op:int) (data:string) ->
                       if_next_msg_len_given_by_parser_ref := None;
                       let low : int = op in
                       let high : int = LittleEndian.get_int data 0 in
                       let offset =
                         Int64.add
                           (Int64.shift_left (Int64.of_int high) 32)
                           (Int64.of_int low)
                       in
                       C2C.FileOffsetReq {offset = offset;}
                    )
                    (client_to_client c_ref)
                );
                let peerinit_token = 0 in
                init_peer_connection sock (local_login ()) "F" peerinit_token;
                client_send
                  ~if_insert_msg_len:false
                  sock
                  (C2C.FileTransferInitReq {token = tx_token;})
              with e ->
                lprintf_nl "Error, \"F\" connection failed. Client=\"%s\", reason=\"%s\""
                  c.client_name (Printexc2.to_string e);
                reset_client_upload c;
              )
            | _ ->
              if !verbose_upload
                then lprintf_nl "Discarded \"F\" connection try. Client=\"%s\", reason=\"no longer in UploadAccepted state, avoid progressing to Uploading from here\""
                     c.client_name
            );

          ) in ()
    )
  | _ -> failwith (Printf.sprintf
         "Warning, discarded \"F\" connection try due to unexpected situation. Client=\"%s\", client_up_state=%s, reason=\"client not in UploadAccepted state as caller/s should have checked\""
           c.client_name (slsk_upload_state_to_str c.client_up_state)
         )


and f_connect_anyhow_core c tx_token =
    (* We F connect for uploading; this follows
       the dir or indir connection method successful for P connect;
       the caller ensures conn method or the IP:port are known. 
       Note: Nicotine+ seems to prefer indir conn only for f conns,
             while Aioslsk would use any of them as I do here *)
    match c.client_p_init with
    | Some MeSentPeerInit _ | Some MeRecvConnectToPeer _ ->
      connect_upload c tx_token
    | _ -> 
      incr requests;
      let conn_to_peer_token = !requests in
      let conn_to_peer_msg = C2S.ConnectToPeerReq {
          token     = conn_to_peer_token;
          name      = c.client_name;
          conn_type = "F";
      } in
      c.client_f_socks <-
        c.client_f_socks
          @ [(conn_to_peer_token, BasicSocket.current_time (), None)];
      if (List.length !connected_servers) <> 0
      then begin
        List.iter ( fun s ->
          do_if_connected s.server_sock (fun sock ->
          if !verbose_msg_servers
          then lprintf_nl "Sending \"F\" ConnectToPeer. Client=\"%s\", token=%d, server=%s"
               c.client_name conn_to_peer_token s.server_name;
               server_send sock conn_to_peer_msg)
        ) !connected_servers
      end else if !verbose_msg_servers
      then lprintf_nl "Discarding \"F\" ConnectToPeer. Client=\"%s\", token=%d, reason=\"no soulseek server is connected\""
           c.client_name conn_to_peer_token

and async_task_f_connect c tx_token (task : slsk_async_task) =
    match c.client_up_state with
    | UploadAccepted (accepted_token,_,_) ->
      if accepted_token = tx_token then
        (match c.client_peer_sock with
           (* TODO is this condition strictly necessary?,
              we re-requested ip:port and that seems enough *)
         | Connection _ ->
           f_connect_anyhow_core c tx_token
         | _ -> ()
        )
    | Uploading _ ->
      if !verbose_upload
      then lprintf_nl "Discarding UploadAfterPReconnect async task actions. Client=\"%s\", reason=\"already in Uploading state\""
           c.client_name
    | _ -> 
      if !verbose_upload
      then lprintf_nl "Discarding UploadAfterPReconnect async task actions. Client=\"%s\", reason=\"no longer in UploadAccepted state\""
           c.client_name

and f_connect_anyhow c tx_token =
    (* Ensure upload is tried the appropiate way for the client;
       note that tx_token is only for creating the async task id *)
    let asynctask =
      let timeout = (BasicSocket.current_time ()) +. before_f_p_reconnect_timeout in
      let retry = 0 in
      let id = (c.client_name, tx_token) in
      let f = async_task_f_connect c tx_token in
      let init_msgs_id = None in
      try
        add_async_task
          c (UploadAfterPReconnect (id, Some f)) timeout retry init_msgs_id
      (* Id already there, do nothing *)
      with ExitWithTask task -> ()
    in
    match c.client_peer_sock with
    | NoConnection ->
      let init_msgs = [] in
      (* Ensure correct ip and client_p_init state is set in c *)
      p_connect_anyhow c init_msgs;
      asynctask
    | ConnectionWaiting _ ->
      asynctask
    | Connection _ ->
      f_connect_anyhow_core c tx_token

and progress_ul_reqs c ~(recv_txreply : C2C.TransferReply.t option) =
    (* helped to recv_txreply param it analyses c.client_up_state
       and c.client_up_requests fields to manage their values to be consistent.

       It is meant to be run by a timer (case where recv_txreply value is None)
       or after receiving related message for uploading
       (case where recv_txreply has it)

       New slsk messages are sent from within this func or from the caller to
       this func, so this func just handles a part of the processing, the
       most common routines.
    *)
    let no_match = ref 0 in
    let call_str = __FUNCTION__ ^ " " ^ c.client_name ^
      (match recv_txreply with None -> ""
       | Some reply ->
        (match reply with C2C.TransferReply.TransferOkReplyReq _ -> " RepliedOk"
         | _-> " RepliedFail")
      )
    in
    if !verbose_upload then lprintf_nl "Called %s" call_str;
    if !verbose_upload then lprintf_nl "before %s: %s"
                                        __FUNCTION__ (c_upload_state_to_str c);
    (match c.client_up_state with
    | Uploading _ | UploadAccepted _ ->
      (* we are already uploading or just about to do so, so do nothing here *)
      ()
    | UploadWaiting (token,sh,peer_sh_name,timestamp) ->
      (* we have sent a TransferRequest to peer and are waiting for a reply;
         we check if we are called due to timeout, case where we remove request
         or due to TransferReply received, case where we act accordingly *)
      let timedout =
        (BasicSocket.current_time () -. timestamp)
        >=
        transfer_reply_ok_response_reception_timeout
      in
      let cancel_current () =
          (* TODO should I also actively notify back to the peer? Seems I can't:
             - UploadDenied Cancelled (aka TransferQueueFailedReq) is meant
               to be sent before TransferRequest
             - UploadFailed is meant to be sent after F conn.
          *)
          if Fifo.empty c.client_up_requests then begin
            c.client_up_state <- UploadIdle;
            clients_to_upload :=
              List.remove_assoc c.client_name !clients_to_upload;
            c.client_up_timeout_enabler := false
          end else begin
            c.client_up_state <- UploadsQueued;
            add_to_clients_to_upload c;
            c.client_up_timeout_enabler := true
          end
      in
      let module TRP = C2C.TransferReply in
      if timedout
      then begin
        if !verbose_upload
        then lprintf_nl
          "Timedout UploadWaiting state, cancelling upload. Client=\"%s\", upload=\"%s\", size=%Ld, token=%d,"
           c.client_name
           (shared_codedname (as_shared sh.shared_impl))
           (shared_size (as_shared sh.shared_impl))
           token;
        cancel_current ()
      end else begin
        match recv_txreply with
        | Some TRP.TransferOkReplyReq t ->
          (* If passed Some RecvReply true, progress to UploadAccepted
             (code anything for that, F conn...)  *)
          if token = t.token then begin
            if !verbose_upload || !verbose_msg_clients
            then
              lprintf_nl "TransferReply Ok received. Client=\"%s\", token=%d, shared=%s%s"
                          c.client_name
                          t.token
                          (shared_codedname (as_shared sh.shared_impl))
                          (match t.size with
                          |Some size -> Printf.sprintf ", size=%Ld" size
                          | None -> "");
              c.client_up_state <- UploadAccepted (token, sh, peer_sh_name);
              f_connect_anyhow c token;
              add_to_clients_to_upload c;
              c.client_up_timeout_enabler := true
            end else if !verbose_upload || !verbose_msg_clients
          then lprintf_nl "TransferReply Ok received for unexpected token. Client=\"%s\", token=%d"
                           c.client_name t.token;
          (* TODO the below two could alternatively be in the QueueUpload state
             instead of here in the TransferReply *)
          sh.shared_impl.impl_shared_requests <-
             sh.shared_impl.impl_shared_requests + 1;
          shared_must_update (as_shared sh.shared_impl);
        | Some TRP.TransferFailReplyReq t ->
          if token = t.token then begin
            if !verbose_upload || !verbose_msg_clients
            then lprintf_nl "TransferReply Fail received. Client=\"%s\", token=%d, shared=%s%s"
                             c.client_name
                             t.token
                             (shared_codedname (as_shared sh.shared_impl))
                             (match t.reason with
                             | Some reason -> ", reason=" ^ (tx_rej_reason_to_str reason)
                             | None -> ""
                             );
            cancel_current ()
          end else if !verbose_upload || !verbose_msg_clients
            then lprintf_nl "TransferReply Fail received but with unexpected token. Client=\"%s\", token=%d"
                             c.client_name t.token
        | None -> ()
      end
    | _ -> no_match := !no_match +1
    );

    (* 
       with cancel_current, c.client_up_requests might be ready for processing new upload,
       hence we check for UploadsQueued state in a separate match after this one
       and not in the same one:
    *)

    (match c.client_up_state with
    | UploadsQueued ->
      (* TODO I don't think this case is possible here? *)
      if Fifo.empty c.client_up_requests then begin
         c.client_up_state = UploadIdle;
         clients_to_upload :=
           List.remove_assoc c.client_name !clients_to_upload;
         c.client_up_timeout_enabler := false
      end else (* process head of c.client_up_requests fifo *)
         incr requests;
         let token = !requests in
         let (sh,peer_sh_name) = Fifo.take c.client_up_requests in
         let timestamp = BasicSocket.current_time () in
         let module TR = C2C.TransferRequest in
         let txrequest_msg = 
             C2C.TransferRequestReq
             { TR.direction=TR.Upload;
               TR.token=token;
               TR.filename=peer_sh_name;
               TR.filesize=(shared_size (as_shared sh.shared_impl));
             }
         in
         c.client_up_state <- UploadWaiting (token,sh,peer_sh_name,timestamp);
         add_to_clients_to_upload c;
         c.client_up_timeout_enabler := true;
         p_connect_anyhow c [txrequest_msg]
    | UploadIdle ->
      if Fifo.empty c.client_up_requests
      then begin
        clients_to_upload := List.remove_assoc c.client_name !clients_to_upload;
        c.client_up_timeout_enabler := false
      end else begin
        c.client_up_state <- UploadsQueued;
        add_to_clients_to_upload c;
        c.client_up_timeout_enabler := true
      end
    | _ -> no_match := !no_match +10
    );

    if !no_match = 11 && !verbose_upload
    then lprintf "Warning, %s did not match any state to process from." call_str
    else if !verbose_upload
         then lprintf_nl "after %s: %s" __FUNCTION__ (c_upload_state_to_str c)
    
and upload_requests_handler () =
    let process = progress_ul_reqs in
    let rec proc_clients_to_upload lst next_lst =
      match lst with
      | [] ->
        clients_to_upload := next_lst
      | (name, c) :: rest_lst ->
        process c None;
        if !(c.client_up_timeout_enabler)
        then proc_clients_to_upload rest_lst (next_lst @ [(name,c)])
        else proc_clients_to_upload rest_lst next_lst
    in
    proc_clients_to_upload !clients_to_upload []


and new_client name =
  try
    Hashtbl.find clients_by_name name 
  with _ ->
      let u = new_user name in
      let rec c = {
          client_client = impl;
          client_country_code = None;
          client_peer_sock = NoConnection;
          client_p_init = None;
          client_nservers_trying_init = (0,0);
          client_init_msgs_id = None;
          client_async_tasks = [];
          client_async_tasks_enabler = ref false;
          client_up_requests =
            (Fifo.create () : (CommonUploads.shared_file*string) Fifo.t);
          client_up_state = UploadIdle;
          client_up_pos = Int64.zero;
          client_up_endpos = Int64.zero;
          client_up_timeout_enabler = ref false;
          client_up_file = None;
          client_up_rate = rate_new ();
          client_session_uploaded = Int64.zero;
          client_total_uploaded = Int64.zero;
          client_down_registered = [];
          client_down_requested = [];
          client_down_actives = [];
          client_session_downloaded = Int64.zero;
          client_total_downloaded = Int64.zero;
          client_f_socks = [];
          server_of_last_priv_msg = None;
          client_name = name;
          client_addr = None;
          client_all_files = None;
          client_receiving = Int64.zero;
          client_connection_control = new_connection_control ();
          client_user = u;
        } and impl = {
          dummy_client_impl with
          impl_client_val = c;
          impl_client_ops = client_ops;
          impl_client_upload = None;
        } in
      c.client_up_rate.rate <- !!average_upload_speed;
      (* Initialice c.client_client with dummy values - except impl_client_num *)
      CommonClient.new_client impl;
      Hashtbl.add clients_by_name name c;
      c

and add_file_client file user orig_filepath =
  let c = new_client user.user_nick in
  if not (List.memq c file.file_clients) then begin
    file.file_clients <- c :: file.file_clients;
    file_add_source (as_file file.file_file) (as_client c.client_client)
  end;
  c.client_down_registered <- List.remove_assoc file c.client_down_registered;
  c.client_down_registered <- (file, orig_filepath) :: c.client_down_registered;
  file.file_assocs_client_orig_filepath <-
    List.remove_assoc c.client_name file.file_assocs_client_orig_filepath;
  file.file_assocs_client_orig_filepath <-
    (c.client_name, orig_filepath) :: file.file_assocs_client_orig_filepath;
  c

and client_to_client c_ref t sock =
  let ip,port,_,_ = ip_port_from_sock sock in
  let ip_port = Printf.sprintf "%s:%s" ip port in
  match !c_ref with
  | None ->
    client_to_client_init c_ref t sock
  | Some c ->
    let username_ip_port = Printf.sprintf "\"%s\" (%s)" c.client_name ip_port in
    if !verbose_msg_clients then begin
        lprintf_nl "IN« Message from peer %s:" username_ip_port;
        C2C.print t;
    end;
  (* check if is 1st response from peer so state can be changed
  if (client_state c) = Connected_initiating
  then set_client_state c (Connected (-1));
  *)
  match t with
  | C2C.FileTransferInitReq t ->
    (* Dl. We receive this as penultimate step before downloading from a peer *)
    (match (client_state c) with
    | Connected _ ->
      if !verbose_msg_clients then
      lprintf_nl "Recv <FileTransferInit, looking for download request. Client=\"%s\", token %d" c.client_name t.token;
      if (List.mem_assoc t.token c.client_down_requested)
      then begin
        if !verbose_msg_clients then
          lprintf_nl "Found matching download request. Client=\"%s\", token=%d"
                      c.client_name t.token;
        f_conn_dl_setup c sock t.token
      end else if !verbose_msg_clients
        then lprintf_nl "Error: download request not found. Client=\"%s\", token=%d"
                         c.client_name t.token
    | _ ->
      if !verbose_msg_clients
      then lprintf_nl "Error: recv <FileTransferInitReq but not in Connection state. Client=\"%s\", token=%d"
                       c.client_name t.token
    )
  | C2C.FileOffsetReq t ->
    (* Ul. We receive this as last step before starting to upload *)
    f_conn_ul_setup c sock t.offset
  | C2C.UploadQueueNotificationReq t ->
    (* being deprecated, t is empty (unit) anyway *)
    ()
  | C2C.TransferRequestReq t ->
    (* Dl. A peer wants to finish the negotiation of an upload to us
       of a share we requested earlier with TransferQueue *)
    let reply_ok file =
        let orig_filepath =
          try
            List.assoc c.client_name file.file_assocs_client_orig_filepath
          with e ->
            failwith (Printf.sprintf "%s exception while extracting an orig_filepath using peer name from file.file_assocs_client_orig_filepath. Client=\"%s\", file=\"%s\""
                      (Printexc2.to_string e)
                      c.client_name
                      (file_best_name (as_file file.file_file))
                     )
        in
        let down_state =
          filename_to_dl_stage_for_client c orig_filepath
        in
        (match down_state with
        | Some RegisteredOnly _ | Some Requested _ ->
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "found down registered for this";
          (match down_state with
          | Some RegisteredOnly _ ->
            c.client_down_requested <-
               c.client_down_requested @ [(t.token, file)]
          | Some Requested (file, old_token) ->
            (* TODO is the below, warning and update,
               correct or shouldn't I abort instead? *)
            if not (old_token = t.token) then begin
              if !verbose_download || !verbose_msg_clients
              then lprintf_nl "Warning, recv <TransferRequest with an old token, updating it. Client=\"%s\", orig_filepath=\"%s\", token=%d, old_token=%d"
                   c.client_name orig_filepath t.token old_token;
              c.client_down_requested <-
                 List.remove_assoc old_token c.client_down_requested;
              c.client_down_requested <-
                 c.client_down_requested @ [(t.token, file)]
            end
          );
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "Replying TransferOkReplyReq. Client=\"%s\", orig_filepath=\"%s\" here, size=%Ld, token=%d"
                          c.client_name orig_filepath t.filesize t.token;
          client_send sock (
            C2C.TransferReplyReq (C2C.TransferReply.TransferOkReplyReq {
              token=t.token;
              size=Some t.filesize;
            })
          )
        | Some ActiveDl _ ->
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "found down actives for this already"
        | Some OldFilesOnly _ ->
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "no down registered for this; and is an old soulseek already downloaded file"
        | Some OtherClients _ ->
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "no down registered for this; although is registered for other client"
        | None ->
          if !verbose_download || !verbose_msg_clients
          then lprintf_nl "no down registered for this"
        )
    in
    let reply_fail reason =
        if !verbose_msg_clients then
           lprintf_nl "Replying TransferFailReply. Client=\"%s\", token=%d, filename=\"%s\", reason=\"%s\""
                      c.client_name t.token t.filename (tx_rej_reason_to_str reason);
        client_send sock (
          C2C.TransferReplyReq (C2C.TransferReply.TransferFailReplyReq {
            token=t.token;
            reason=Some reason;
          })
        )
    in
    if t.direction = Upload then
      match (
        try
         let key =
           (c.client_name, t.filename, t.filesize)
         in
         Some ( Hashtbl.find files_by_key key )
        with Not_found -> None
      ) with
      | None ->
        if !verbose_msg_clients then begin
           lprintf_nl "Recv <TransferRequest, but (filename, size) did not point to any registered download. Client=\"%s\", token=%d, filename=\"%s\", size=%Ld"
                   c.client_name t.token t.filename t.filesize;
           (* how to tell peer so it stops retrying? With Cancelled
              peer gui will show Cancelled but still could retry *)
           reply_fail Cancelled 
        end
      | Some file ->
        if !verbose_msg_clients then
           lprintf_nl "Recv <TransferRequest. Client=\"%s\", token=%d, filename=\"%s\", size=%Ld"
                      c.client_name t.token t.filename t.filesize;
        let filename =
          file_best_name (as_file file.file_file)
        in
        if !verbose_msg_clients then
          lprintf_nl "Found related download. File=%s" filename;
        if t.filesize <> file_size file then begin
          if !verbose_msg_clients then
          lprintf_nl "Non matching download size. Filename=\"%s\", size=%Ld, size_requested=%Ld" filename (file_size file) t.filesize;
          client_send sock (
            C2C.TransferReplyReq (C2C.TransferReply.TransferFailReplyReq {
              token=t.token;
              reason=Some FileNotShared;
            })
          )
        end else
          match (file_state file) with
          | FileNew        | FileDownloading ->
            (* ...new_file func sets FileNew, then FileDownloading;
               SlskClients.Download mod sets FileDownloaded when done *)
            if !verbose_msg_clients then
            lprintf_nl "calling at first reply_ok, but analysing further the download status:";
            (try
              reply_ok file 
             with e -> lprintf_nl "Exception while replying ok to TransferRequest: %s"
                                   (Printexc2.to_string e)
            )
          | FileDownloaded | FileShared                 -> reply_fail Complete
          | FileQueued     | FilePaused | FileAborted _ -> reply_fail Queued
            (* Still the peer could re-retry later: *)
          | FileCancelled                               -> reply_fail Cancelled
    else begin
      if !verbose_msg_clients then
      lprintf_nl "Recv <TransferRequest but with legacy and unsupported Download direction. Client=\"%s\""
                  c.client_name;
      (* TODO what other reason string to send otherwise if any ? *)
      client_send sock (
        C2C.TransferReplyReq (C2C.TransferReply.TransferFailReplyReq {
          token=t.token;
          reason=Some (Unknown "Direction not supported");
        })
      )
    end
  | C2C.TransferReplyReq t ->
    (* Ul. *)
    let module TR = C2C.TransferReply in 
    let call_process reply =
      (*
      let pre_up_state = slsk_upload_state_to_str c.client_up_state in
      let post_up_state = slsk_upload_state_to_str c.client_up_state in
      if !verbose_msg_clients then
         lprintf_nl
           "Received TransferReply. Client %s upload state went from %s to %s"
            c.client_name pre_up_state post_up_state
      *)
      progress_ul_reqs c ~recv_txreply:(Some reply)
    in
    (match t with
    | TR.TransferOkReplyReq   tt ->
      call_process t
    | TR.TransferFailReplyReq tt ->
      (* I can acknowledge this sending an UploadFailed *)
      (match upload_token_to_filename c tt.token with
      | None ->
        if !verbose_upload
        then lprintf_nl "Recv <TransferFailReply but with incorrect token. Client=\"%s\", token=%d"
             c.client_name tt.token
      | Some (_, peer_sh_name) ->
        (match (is_upload_requested_or_processing c peer_sh_name) with
        | Some (sh, requested_already, being_processed_already) ->
          (match tt.reason with
          | Some Cancelled ->
            client_send sock (
              C2C.UploadFailedReq { filename=peer_sh_name; }
            )
          )
        )
      );
      (* finally: *)
      call_process t;
    )
  | C2C.TransferQueueReq t ->
    (* Ul. Peer asking for us pushing a sh, so us uploading request;
       check not already being downloaded or requested, then add to fifo *)
    let filename_pathfix = slasher t.filename in
    (match (is_upload_requested_or_processing c t.filename) with
    | None ->
      if !verbose_msg_clients
      then lprintf_nl "Recv <TransferQueue but share was not found. Client=\"%s\", share=\"%s\" here"
                       c.client_name filename_pathfix;
      client_send sock (C2C.TransferQueueFailedReq {
        filename = t.filename;
        reason = FileNotShared;
      })
    | Some (sh, requested_already, being_processed_already) ->
      if !verbose_upload
      then lprintf_nl "Analysing received TransferQueue. Client=\"%s\", requested_already=%b, being_processed_already=%b, filename=\"%s\" here"
                       c.client_name
                       requested_already
                       being_processed_already
                       filename_pathfix;
      if (not requested_already) && (not being_processed_already)
      then begin
        if !verbose_msg_clients || !verbose_upload then
        lprintf_nl "Found share requested by peer, adding to this peer upload queue. Client=\"%s\", share=%s"
                    c.client_name
                    (if filename_pathfix = t.filename
                     then Printf.sprintf "\"%s\"" filename_pathfix
                     else Printf.sprintf "\"%s\" (requested as \"%s\")"
                                          filename_pathfix t.filename);
        Fifo.put c.client_up_requests (sh,t.filename);
        progress_ul_reqs c ~recv_txreply:None;
        client_must_update (as_client c.client_client)
        end
      else begin
        if !verbose_msg_clients || !verbose_upload then
        lprintf_nl "Found already queued the share requested by peer. Client=\"%s\", filename=%s"
                    c.client_name
                    (if filename_pathfix = t.filename
                    then Printf.sprintf "\"%s\"" filename_pathfix
                    else Printf.sprintf "\"%s\" (requested as \"%s\")"
                                         filename_pathfix t.filename);
        (* TODO if I send below TransferQueueFailed
           Nicotine+ seems to mark its dl as Cancelled; it should
           do nothing instead, I removed this (although if cancelled,
           there would be a retry later; uncomment?)
        client_send sock (C2C.TransferQueueFailedReq {
          filename=t.filename;
          reason=Queued;
        })
        *)
      end
      (* TODO I set below stats setting in FileOffset handling instead;
         alternatively I could do it here:
      sh.impl_shared_requests <- sh.impl_shared_requests + 1;
      shared_must_update (as_shared sh);
      *)
    )
  | C2C.TransferQueueFailedReq t ->
    (* Dl. Reply to a TransferQueue from us, so peer does not upload our
       request. Aka UploadDenied.
       Check if it is being requested downloaded, if yes do nothing;
       otherwise remove from requested and registered *)
    let reason_str = (tx_rej_reason_to_str t.reason) in
    (match (
      (* I use client_down_registered since I can not use files_by_key
         due to the message not containing size,
         but later I re-examine the client_down_registered situation...
         TODO: simplify? *)
      try
          let file_opt =
            List.find_opt (fun (_,orig_filepath) ->
              orig_filepath = t.filename) c.client_down_registered
          in
          let file = (match file_opt with
          | None -> raise Not_found
          | Some (file,_) ->
            remove_file_from_hashtbl file;
            file
          ) in
          Some file
      with Not_found -> None
    ) with
      | None ->
        if !verbose_msg_clients then begin
           lprintf_nl "Recv <TransferQueueFailedReq. Client=\"%s\", filename=\"%s\", reason %s"
                   c.client_name t.filename reason_str;
           lprintf_nl "file name %s did not point to any download file" t.filename
        end
      | Some file ->
        if !verbose_msg_clients then
           lprintf_nl "Recv <TransferQueueFailedReq. Client=\"%s\", orig_filepath=\"%s\", size=%Ld, reason=\"%s\""
                       c.client_name t.filename (file_size file) reason_str;
        let down_state =
          filename_to_dl_stage_for_client c t.filename
        in
        (* 1st, handle the effect in our (this client) representation;
           actions partly vary per rej reason as expected
        *)
        (match down_state with
         | Some RegisteredOnly (stored_file, _) ->
           c.client_down_registered <-
             List.remove_assoc stored_file c.client_down_registered;
         | Some Requested (stored_file, stored_token) ->
             c.client_down_requested <-
                List.remove_assoc stored_token c.client_down_requested;
             c.client_down_registered <-
                List.remove_assoc stored_file c.client_down_registered;
         | _ -> ()
        );
        if t.reason = Queued then begin
           (* ...so we queued it already;
              do not call CommonFile.file_queue file, what would
              avoid asking peer for the file since that only happens
              if FileDownloading state is preserved. But act on the client:
           *)
           set_client_state c (Connected 0);
           client_must_update (as_client c.client_client)
        end else begin
          (* 2nd, handle the effect in our file representation;
             actions partly vary per rej reason as expected
          *)
          if t.reason = Cancelled || t.reason = FileNotShared then begin
            (* I can not set FileCancelled, since otherwise
             CommonInteractive.file_cancel will never work straight;
             also if I call file_cancel, it will fully remove the file
             (gui, disk) what the user might not like.
             I could call CommonFile.file_pause instead, then set FileAborted
             so it remains paused, informs aborted and can be
             CommonFile.file_resume'ed or CommonInteractive.file_cancel'ed
             by the user from there
             In:
             - telnet    : in "vd" appears as paused,
                           it shows "Aborted <reason>"
                           and has red color. Ok.
             - web ui    : it appears as paused
                           but nothing indicates it is aborted.
                           Enough, but not ideal.
             - sancho gui: it just dissapears. Ko: this is bad since user can not
                           cancel it and so file record, temp file in fs etc
                           remains unnoticed; this is caused by sancho only showing
                           Queued or Paused downloads
                           (see Transfer tab, right click on
                            Downloads(<n>) banner below,
                            and check Show item in the menu); so sancho's bug?
             TODO improve this.
            *)
            if List.length file.file_clients = 1
               && (List.hd file.file_clients).client_name = c.client_name
            then begin
              let abort_message = 
                (Printf.sprintf "Soulseek pausing and setting FileAborted after reciving TransferQueueFailedReq. File=\"%s\", size=%Ld bytes, peer=\"%s\", reason=\"%s\", temp_file=%s. Note that this is only peer for that temp file.\n")
                                 t.filename (file_size file)
                                 c.client_name
                                 reason_str
                                 (file_disk_name (as_file file.file_file))
              in
              lprintf_nl "%s" abort_message;
              CommonEvent.add_event (Console_message_event
                (Printf.sprintf "\n%s %s" (log_time ()) abort_message)
              );
              CommonFile.file_pause (as_file file.file_file);
              update_file_state (file.file_file) (FileAborted reason_str)
            (* It seems safer to not remove last client; as of now only when
               we initiate a dl interactively, or when parsing files.ini
               during startup, a client is added to a file;
               so if I delete last client, nothing seems
               re-adding anyone; best is it is removed when user just
               evaluates and cancel dl. Otherwise, remove client from file:
            *)
            end else if List.length file.file_clients > 1
               && List.memq c file.file_clients
            then begin
              file.file_clients <-
                List2.removeq c file.file_clients;
              file.file_assocs_client_orig_filepath <-
                List.remove_assoc
                  c.client_name file.file_assocs_client_orig_filepath;
              file_remove_source
                (as_file file.file_file) (as_client c.client_client)
            end
          end;
        end
    )
  | C2C.PlaceInQueueReplyReq t ->
    (* Dl. Received the place in peers queue *)
    lprintf_nl "Download queued peer side. Place=%d, file=\"%s\", client=\"%s\""
                t.place t.filename c.client_name;
    (match client_state c with
    | Connected _ ->
      set_client_state c (Connected t.place);
      client_must_update (as_client c.client_client)
    )
  | C2C.PlaceInQueueRequestReq t ->
    (* I take advantage of checking if we are really handling this request
       or, e.g. due to a core restart, we know nothing about it
       so peer should re-request it.
       Hence I potentially send first a TransferQueueFailedReq,
       then the actual PlaceInqueueReplyReq this is asking for
       TODO alternatively, if we know nothing about this request,
            should I take this init_msgs like a TransferQueue
            and register it for upload, then send the place in queue?
    *)
    let filename_pathfix = slasher t.filename in
    let ul_gnl_status = is_upload_requested_or_processing c t.filename in
    (match ul_gnl_status with
    | None ->
      if !verbose_msg_clients || !verbose_upload then
      lprintf_nl "Recv <PlaceInQueueRequestReq but could not find share. Client=\"%s\", share=\"%s\" here"
                  c.client_name filename_pathfix;
      client_send sock (TransferQueueFailedReq {
         filename=t.filename;
         reason=FileNotShared; 
      })
    | Some (sh, requested_already, being_processed_already) ->
      if (not requested_already) && (not being_processed_already) then begin
        if !verbose_msg_clients || !verbose_upload then
          lprintf_nl "Recv <PlaceInQueueRequest but could not find share as being already queued/processed for upload. Client=\"%s\", share=\"%s\" here"
                      c.client_name filename_pathfix;
        client_send sock (TransferQueueFailedReq {
          filename=t.filename;
          reason=Cancelled;
          (* Cancelled seems to enable (or at least does not seem to disable)
             re-request TxQueue auto after 5min. So I am seeing:
             - 1st TxQueue received, due to a bug it remains queued and no
               upload happens, then
             - 5min later PlaceInQueueRequest is received,
               TxQueueFailed Cancelled is sent
               and Nicotine+ marks its dl as Cancelled in its GUI
             - 5min later TxQueue is received from peer again,
               TxRequestReply Queued is sent
               and Nicotine+ marks its dl as Queued in its GUI; loop restarts 
          *)
        })
      end
    );

    (* About the actual place in queue:
       mldonkey commonUploads code has pending_slots_map (an intmap) to
       store clients queued for upload, but they are chosen randomly to get
       an slot and so enter into uploaders, and actual upload_clients fifo.
       So we can only give a worst case number, would be the changing lenght of
       pending_slots_map while c is there and c.client_up_file has t.filename
       ...Not a precise solution, I should think of commenting out this for now:
       TODO
    *)
    let place_in_client_queue =
      let counter_ref = ref 1 in
      let position_ref = ref 0 in
      List.iter (fun (_,sh_peer_name) ->
        if sh_peer_name = t.filename
        then position_ref := !counter_ref
        else counter_ref := !counter_ref +1
      ) (Fifo.to_list c.client_up_requests);
      !position_ref
    in
    let place_in_system_queue_max =
      let c_num = (client_num (as_client c.client_client)) in
      if (Intmap.mem c_num !CommonUploads.pending_slots_map)
         && (match c.client_up_file with
             | None -> false
             | Some file ->
               file_best_name (as_file file.file_file) =
                 (Filename.basename filename_pathfix)
         )
      then Intmap.length !CommonUploads.pending_slots_map
      else 0
    in
    let place_final =
      place_in_client_queue + place_in_system_queue_max
    in
    if place_final <> 0 then
      client_send sock (C2C.PlaceInQueueReplyReq {
        filename = t.filename;
        place = place_final;
      })
  | C2C.UploadFailedReq t ->
    (* Dl. We are the downloader and peer, the uploader, sends this is due to:
       - a file connection of an active upload closes
       - soulseek NS clients can also send this message
         when a file cannot be read
       - maybe also to acknowledge a TransferReply Fail
         sent from us to peer earlier
    *)
    let _, dl_stage_opt =
      try
        filename_to_dl_stage [c] t.filename
      with _ -> c, None
    in
    (match (dl_stage_to_file_except_otherclients dl_stage_opt) with
    | Some file ->
      (match (file_state file) with
       | FileDownloading ->
         if !verbose_download
         then lprintf_nl "Disconnected download before completed; we will retry. Client=\"%s\", filename=\"%s\""
                         c.client_name (file_best_name (as_file file.file_file))
      )
    )
  | C2C.FileSearchResultReq t ->
    (* we store file search response from peer *)
    let module SR = C2C.FileSearchResult in
    if !verbose_msg_clients
    then lprintf_nl "Recv <FileSearchResult, storing search result. Client=\"%s\", id=%d"
                     t.SR.user t.SR.id;
    let u = new_user t.SR.user in
    (try
      let q = List.assoc t.SR.id !SlskGlobals.searches in
      List.iter (fun file ->
          try
            let r = new_result c.client_name file.C2C.file_name file.C2C.file_size in
            add_result_source r u file.C2C.file_name;
            search_add_result true q r
          with e ->
              lprintf_nl "Exception %s for file %s" 
                (Printexc2.to_string e) file.C2C.file_name
      ) t.SR.results
    with Not_found ->
      lprintf_nl "Recv <FileSearchResult, but id not found. Client=\"%s\", id=%d"
                  t.SR.user t.SR.id
    )
  | C2C.GetSharedFileListReq ->
    (* Send peer a list of all our shares extracted from
       CommonUploads.shared_files and organized as an ordered
       list of SlskProtocol.dir
       TODO cache this so we don't need to recalculate it over and over again
    *)
    (* No filter, so I get full SharedFileList *)
    let parentdir_filter = "" in
    let dirlist =
      (extract_dirs
         parentdir_filter (Hashtbl2.to_list CommonUploads.shared_files) [])
    in
    client_send sock (
      C2C.SharedFileListReq { dirs = dirlist;
                              unknown = 0;
                              locked_dirs = [];
      }
    )
  | C2C.SharedFileListReq t ->
    (* Store peer response to our C2C.GetSharedFileListReq *)

    let guess_path_separator path =
      (* clients such as nicotine+ seems to work ok even if this guess fails *)
      let with_fwslash = List.length (String.split_on_char '/' path) in
      let with_bkslash = List.length (String.split_on_char '\\' path) in
      if with_fwslash = with_bkslash
      then Filename.dir_sep
      else if with_fwslash > with_bkslash then "/"
      else "\\"
    in

    let concat path_sep dirname filename =
      let l = String.length dirname in
      if l = 0 || (Printf.sprintf "%c" dirname.[l-1]) = path_sep
      then dirname ^ filename
      else dirname ^ path_sep ^ filename
    in

    let rec build_filelist (dir:C2C.dir) files accumfiles =
        match files with
        | [] -> accumfiles
        | f :: restfiles ->
          let result_orig_filepath =
            (concat (guess_path_separator dir.dir_name) dir.dir_name f.C2C.file_name)
          in
          let r =
            new_result c.client_name result_orig_filepath f.C2C.file_size
          in
          add_result_source r c.client_user result_orig_filepath;
          client_new_file (as_client c.client_client) dir.dir_name r;
          build_filelist dir restfiles ( accumfiles @ [(dir.dir_name, r)] )
    in

    let rec build_dirlist dirs accum =
      match dirs with
      | [] -> accum
      | d :: restdirs ->
        build_dirlist restdirs ( accum @ (build_filelist d d.files []) )
    in
    (* TODO for now, I discard t.locked_dirs *)
    let dir_result_list = build_dirlist (t.dirs:C2C.dir list) []
    in
    c.client_all_files <- (Some dir_result_list)
  | C2C.FolderContentsRequestReq t ->
    let parentdir_filter = t.dir in (* get only the files tree under t.dir *)
    let dirlist =
      (extract_dirs parentdir_filter
        (Hashtbl2.to_list CommonUploads.shared_files) [])
    in
    client_send sock (
      C2C.FolderContentsResponseReq {
        token   = t.token;
        dir_name = t.dir;
        subdirs  = dirlist;
      }
    )
  | C2C.FolderContentsResponseReq t ->
    (* we don't have yet a way of sending a FolderContentsRequest
       message from the GUI/Web/Telnet interfaces, so no need to code
       handling its reponse yet (albeit if debug messages is enabled
       it would be printed in the screen by the parser if received) *)
    ()
  | C2C.UserInfoRequestReq t ->
    let pic : bytes =
      try
        (Bytes.of_string (Base64.decode !!userinfo_pic_b64))
      with _ ->
        lprintf_nl "Warning, could not decode userinfo pic from config";
        Bytes.empty
    in
    let has_pic = if Bytes.length pic = 0 then false else true in
    client_send sock (
      C2C.UserInfoResponseReq {
        description      = !!userinfo_description;
        has_pic          = has_pic;
        pic              = if has_pic then Some pic else None;
        total_upl        = !!max_upload_slots;
        queue_size       =   (Intmap.length !CommonUploads.pending_slots_map)
                           + List.fold_left ( fun accum c ->
                               accum + (Fifo.length c.client_up_requests)
                             ) 0 (Hashtbl2.to_list clients_by_name);
        has_slots_free   = (Intmap.length !CommonClient.uploaders)
                           <
                           !!max_upload_slots;
        upload_permitted = (match !!userinfo_upload_permitted with
                            | 0 -> Some C2C.UserInfoResponse.NoOne
                            | 1 -> Some C2C.UserInfoResponse.EveryOne
                              (* Avoid any response, its an optional value *)
                            | _ -> None
        );
      }
    )
  | C2C.UserInfoResponseReq t ->
    (* TODO we could have new fields in SlskTypes.user record
       and fill them from here to be used later;
       e.g. upload_policy
    *)
    ()
  | _ ->
      lprintf_nl "Unhandled message from client:";
      SlskProtocol.C2C.print t;
      lprint_newline () 


and client_to_client_init c_ref t sock =
  (* client not connected yet, this is for doing so
     with PeerInit P or PeerPierceFirewall *)
  let ip,port,_,_ = ip_port_from_sock sock in
  let ip_port = Printf.sprintf "%s:%s" ip port in
  if !verbose_msg_clients then begin
      lprintf_nl "IN« Message initialization from peer %s:" ip_port;
      C2C.print t;
  end;
  match t with
   | C2C.PeerInitReq t ->
     let username_ip_port = Printf.sprintf "\"%s\" (%s)" t.name ip_port
     in
     (match t.conn_type with
     | "P" ->
       let c = new_client t.name in
       (match c.client_peer_sock with
       | Connection _ ->
         if !verbose_msg_clients
         then lprintf_nl "Recv <PeerInit \"%s\" but we are already connected, closing this new socket. Client=\"%s\", state=\"%s:%s\", conn_tries=\"%s\""
                t.conn_type username_ip_port
                (peer_sock_state_to_str c.client_peer_sock)
                (p_init_state_to_str c.client_p_init)
                (init_msgs_id_to_str c);
         close sock (Closed_for_error
           (Printf.sprintf "already P connected %s" username_ip_port)
         )
       | ConnectionWaiting _ | NoConnection ->
         let old_peer_state = (peer_sock_state_to_str c.client_peer_sock) in
         (* if ConnectionWaiting, a connect block of code we initiated is queued
            but at the same this message is the result of a received new
            connection, but that can not set the client as ConnectionWaiting,
            and it has been allowed; so that ConnectionWaiting case is unlikey
            and we will enter here due to NoConnection one, so we just: *)
         cancel_ctoken_if_connwait c;
         c.client_addr <- Some (peer_addr sock);
         c.client_p_init <- Some (MeRecvPeerInit t.token);
         if List.length c.client_down_actives <> 0
            && (match client_state c with Connected_downloading _ -> true | _ -> false)
         then ()
         else set_client_state c (Connected (-1));
         c.client_peer_sock <- Connection sock;
         TcpBufferedSocket.set_closer sock (fun sock close_reason ->
           disconnect_p c close_reason
         );
         check_client_country_code c;
         connection_ok c.client_connection_control;
         (* Check if there is a pending async
            action after a reconnect event, eg: *)
         (match c.client_init_msgs_id with
          | None -> ()
          | Some ((id_name,id_idx),peer_init_trying,conn_to_peer_trying) ->
            let old_conn_tries_str = (init_msgs_id_to_str c) in
            let init_msgs = ok_conn_try c in
            if !verbose_msg_clients
            then lprintf_nl "Found %d pending messages to client when it connected to us (dir), sending them. Client=\"%s\", state=\"%s:%s\", old_conn_tries=\"%s\""
                   (List.length init_msgs)
                   c.client_name
                   (peer_sock_state_to_str c.client_peer_sock)
                   (p_init_state_to_str c.client_p_init)
                   old_conn_tries_str;
            List.iter (fun msg -> client_send sock msg) init_msgs
         );
         (* Check also if this is related to a ready upload from us *)
         (match c.client_up_state with
          | UploadAccepted (token_stored, _, _) ->
            let id = (c.client_name,token_stored) in
            (try
              consume_async_task_by_id c (UploadAfterPReconnect (id, None))
            with e ->
              lprintf_nl "Failed upload after direct P reconnect due to async task exception. Client=\"%s\", upload=\"%s\", exception=\"%s\""
                          c.client_name
                          (slsk_upload_state_to_str c.client_up_state)
                          (Printexc2.to_string e)
            )
          | _ -> ()
         );
         c_ref := Some c;
         let if_next_msg_len_given_by_parser_ref : int option ref = ref None in
         let allow_1byte_opcodes = true in
         let file_tx_mode_ref = ref false in
         TcpBufferedSocket.set_reader sock ( 
           soulseek_handler_generic
             if_next_msg_len_given_by_parser_ref
             allow_1byte_opcodes
             (C2C.parse file_tx_mode_ref)
             (client_to_client c_ref)
         );
         client_must_update (as_client c.client_client);
         if !verbose_msg_clients
         then lprintf_nl "Recv <PeerInit \"%s\" and client connected. Client=%s, state=\"%s:%s\", state_old=\"%s\", conn_tries=\"%s\""
           t.conn_type
           username_ip_port
           (string_of_connection_state (client_state c))
           (p_init_state_to_str c.client_p_init)
           old_peer_state
           (init_msgs_id_to_str c)
       )
     | "F" ->
       (* Dl. Initial dl setup happens in P conn, see wrapper func;
          we reach this point here for F conn setup
          to receive C2C.FileTransferInit right after *)
       (match !c_ref with
       | None -> 
         (try
           let c = Hashtbl.find clients_by_name t.name in
           (match c.client_peer_sock with
           | Connection _ ->
             c_ref := Some c;
             if !verbose_msg_clients
             then lprintf_nl "Recv <PeerInit \"%s\" and client connected. Client=\"%s\" (%s), token=%d"
                             t.conn_type t.name ip_port t.token
           | _ ->
             if !verbose_msg_clients
             then lprintf_nl "Error. Recv <PeerInit \"%s\" but peer not connected, disconnecting. Client=\"%s\" (%s), reason=\"client not already P connected to us so is unlikely that this dl has been negotiated rightfully earlier\""
                              t.conn_type t.name ip_port;
             close sock (Closed_for_error
               (Printf.sprintf "PeerInit F when no P connected %s" username_ip_port)
             )
           )
         with _ ->
           close sock (Closed_for_error
             (Printf.sprintf "Error: recv <PeerInit \"%s\" but client is unknown. Client=\"%s\" (%s)"
                              t.conn_type t.name ip_port)
           )
         )
       | Some c ->
         close sock (Closed_for_error
           (Printf.sprintf "Error: recv <PeerInit \"%s\" but conn seemed already being initialized earlier. Client=\"%s\" (%s)"
             t.conn_type c.client_name ip_port)
         )
       )
     | _ ->
        if !verbose_msg_clients then
           lprintf_nl "Unknown peer init connection type \"%s\", disconnecting. Client=\"%s\""
             t.conn_type username_ip_port;
        close sock (Closed_for_error
          (Printf.sprintf "peer init conn type %s from %s before p initialization"
             t.conn_type username_ip_port
          )
        )
     )
   | C2C.PeerPierceFirewallReq t ->
     (* we receive a PeerPierceFirewall
        - to confirm a P conn,
          we look for the token that started it in c.client_p_init 
        - or to confirm an F conn;
          nowadays the requestor of any F conn is an uploader,
          so we look for the token that started it in c.client_up_state
        - note: we do not support yet D conns, so we don't request them
                earlier during sent ConnectToPeer message.
     *)
     let c_match_found = ref false in

     (* "P" connection case: *)
     (try
       Hashtbl.iter (fun _ c ->
        match c.client_peer_sock with
        | ConnectionWaiting _ | NoConnection ->
          let old_peer_state = (peer_sock_state_to_str c.client_peer_sock) in
          (match c.client_p_init with
          | Some MeSentConnectToPeerWaiting stored_token ->
            let old_p_init = (p_init_state_to_str c.client_p_init) in
            if stored_token = t.token then begin
              c_match_found := true;
              cancel_ctoken_if_connwait c;
              (* Finish setting up indirect P connection
                 and send any pending messages to this peer *)
              c.client_addr <- Some (peer_addr sock);
              c.client_p_init <- Some (MeSentConnectToPeer t.token);
              c.client_peer_sock <- Connection sock;
              if List.length c.client_down_actives <> 0
                 && (match client_state c with
                     | Connected_downloading _ -> true
                     | _ -> false
              )
              then ()
              else set_client_state c (Connected (-1));
              TcpBufferedSocket.set_closer sock (fun sock close_reason ->
                disconnect_p c close_reason
              );
              check_client_country_code c;
              connection_ok c.client_connection_control;
              (* Check if there is a pending async action
                 after a reconnect event, eg: *)
              (match c.client_up_state with
               | UploadAccepted (token_stored, _, _) ->
                 let id = (c.client_name,token_stored) in
                 (try
                   consume_async_task_by_id c (UploadAfterPReconnect (id, None))
                 with e ->
                   if !verbose_msg_clients || !verbose_upload then
                   lprintf_nl "Failed upload after indirect P reconnect due to async task exception. Client=\"%s\", upload=\"%s\", exception=\"%s\""
                              c.client_name
                              (slsk_upload_state_to_str c.client_up_state)
                              (Printexc2.to_string e)
                 )
               | _ -> ()
              );
              c_ref := Some c;
              let if_next_msg_len_given_by_parser_ref : int option ref =
                  ref None
              in
              let allow_1byte_opcodes = true in
              let file_tx_mode_ref = ref false in
              TcpBufferedSocket.set_reader sock (
                soulseek_handler_generic
                  if_next_msg_len_given_by_parser_ref
                  allow_1byte_opcodes
                  (C2C.parse file_tx_mode_ref)
                  (client_to_client c_ref)
              );
              let id = c.client_name in
              (try
                consume_async_task_by_id c (
                  ClientSendMsgsAfterConnectToPeer (id, None)
                )
              with e ->
                   if !verbose_msg_clients then
                   lprintf_nl "Failed sending messages to client after indirect P connect due to async task exception. Client=\"%s\", exception=\"%s\""
                              c.client_name (Printexc2.to_string e)
              );
              client_must_update (as_client c.client_client);
              if !verbose_msg_clients
              then lprintf_nl "Connected, recv <PeerPierceFirewall \"P\" successfully. Client=\"%s\" (%s), token=%d, state=\"%s:%s\", state_old=\"%s:%s\", conn_tries=\"%s\""
                   c.client_name ip_port t.token
                   (peer_sock_state_to_str c.client_peer_sock)
                   (p_init_state_to_str c.client_p_init)
                   old_peer_state
                   old_p_init
                   (init_msgs_id_to_str c);
              raise (ExitWithClient c)
             end
          | _ -> ()
          )
        | Connection _ ->
          (match c.client_p_init with
          | Some MeSentConnectToPeer stored_token ->
            if stored_token = t.token then begin
               (* note multiserver: if we received multiple PeerPierceFw
                  messages due to sending ConnToPeer to many servers the
                  peer is also connected to, only 1st one would be processed,
                  rest would be discarded here.
                  No need to remove async task since that already happened. *)
              if !verbose_msg_clients
              then lprintf_nl "Recv <PeerPierceFirewall but already \"P\" connected via PeerPierceFirewall. Client=\"%s\" (%s), token=%d"
                               c.client_name ip_port t.token;
              close sock (Closed_for_error
                (Printf.sprintf "Recv <PeerPierceFirewall but already \"P\" connected via PeerPierceFirewall %d from %s (%s) when received a duplicate"
                 t.token c.client_name ip_port)
              );
              c_match_found := true;
              raise (ExitWithClient c)
            end
          | _ -> ()
          )
       ) clients_by_name
     with
     | ExitWithClient c ->
       if !verbose_msg_clients
       then lprintf_nl "Client found and setup after recv <PeerPierceFirewall \"P\". Client=\"%s\" (%s), token=%d"
            c.client_name ip_port t.token
       (* Continue, maybe is for an F conn *)
     | e ->
       if !verbose_msg_clients
       then lprintf_nl "Warning. Could not determine, due to an exception, if a client was waiting for a recv <PeerPierceFirewall \"P\" message. Token=%d, address=%s, reason=\"%s\""                      
            t.token ip_port (Printexc2.to_string e)
     ); 
   (* "F" connection case;
      check if this PeerPierceInit message refers to an F connection instead *)
     if not !c_match_found then begin
       let c_opt : client option = List.find_opt (fun c ->
           (* filter out expired requests;
              also take advantage of this loop to setup
              a couple of other things as well see below *)
           let rec local_process_items token list accum =
             let update_sock = ref false in
             match list with
             | [] -> accum 
             | e :: rest ->
               let expired =
                 (match e with
                   (stored_token, stored_timestamp, stored_sock_opt) ->
                    (match stored_sock_opt with
                     | None ->
                       (* Piggyback here identifying PeerPierceFirewall
                          request so you establish this client as target one,
                          plus mark this element to add sock info *)
                       if stored_token = token
                       then begin
                            c_match_found := true;
                            update_sock := true
                       end;
                       (* ...then, fulfill expire assignment,
                          main purpose of this loop *)
                       ( BasicSocket.current_time () -. stored_timestamp )
                       >
                       transfer_request_response_reception_timeout
                       (* Expiring only makes sense for ConnectToPeer
                          requests we initiated *)
                     | _ -> false
                    )
                 )
               in
               if expired
               then begin
                 if !c_match_found then begin
                   if !verbose_msg_clients
                   then lprintf_nl "Recv <PeerPierceFirewall \"F\" but token expired already. Client=\"%s\" (%s), token=%d"
                                    c.client_name ip_port t.token
                 end;
                 c_match_found := false;
                 update_sock := false;
                 local_process_items token rest accum
               end else if !update_sock then begin
                 update_sock := false;
                 (match e with (stored_token, stored_timestamp, _) ->
                    local_process_items token rest (
                      (stored_token, stored_timestamp, Some sock) :: accum
                    )
                 )
                 (* TODO actually this case
                    will never happen if all correct? so I could remove it *)
                 end else local_process_items token rest ( e :: accum)
           in
           c.client_f_socks <-
             local_process_items t.token c.client_f_socks [];
           !c_match_found
       ) (Hashtbl2.to_list clients_by_name)
       in
       (match c_opt with
       | None -> ()
       | Some c ->
         c_ref := Some c;
         if !verbose_msg_clients
         then lprintf_nl "Client found and processed for recv <PeerPierceFirewall \"F\". Client=\"%s\" (%s), token=%d"
                            c.client_name ip_port t.token;
         (* Ul. We receive an F PeerPierceFirewall
            for an upload F conn, hence: *)
         (match (client_state c) with
           (* TODO is strictly necessary this P check ? remove if not *)
         | Connected _ ->
           (match c.client_up_state with
           | UploadAccepted (accepted_token, sh, peer_sh_name) ->
             c.client_up_state <-
               (Uploading (accepted_token, sh, peer_sh_name, sock));
             (* Real value will be set after recv FileOffset n from peer *)
             c.client_up_pos <- Int64.minus_one;
             (* this closer expects client_up_state be Uploading,
                hence is after previous lines *)
             set_closer sock (fun sock reason -> disconnect_f_upload c sock reason);
             (* rtimeout is set to 30.0 and later to 120 when we read while dl'ing *)
             set_rtimeout sock 30.;
             let if_next_msg_len_given_by_parser_ref : int option ref = ref (Some 8) in
             let allow_1byte_opcodes = false in
             TcpBufferedSocket.set_reader sock (
               soulseek_handler_generic
                 if_next_msg_len_given_by_parser_ref
                 allow_1byte_opcodes
                 (* below func seems enough as parser in
                    the particular case of FileOffset:
                    op int is, in this case, the low bits of the int64 size
                    offset value since FileOffset
                    has no opcode in front but straight an int64
                    representing a size, so data are the high bits *)
                 (fun
                    if_next_msg_len_given_by_parser_ref
                    (op:int)
                    (data:string)
                    ->
                    if_next_msg_len_given_by_parser_ref := None;
                    let low : int = op in
                    let high : int = LittleEndian.get_int data 0 in
                    let offset =
                      Int64.add
                        (Int64.shift_left (Int64.of_int high) 32)
                        (Int64.of_int low)
                    in
                    C2C.FileOffsetReq {offset = offset;})
                 (client_to_client c_ref)
             );
             client_send ~if_insert_msg_len:false sock (
               C2C.FileTransferInitReq {token=accepted_token}
             )
           | _ ->
             if !verbose_msg_clients then
               lprintf_nl "Error: recv <PeerPierceFirewall \"F\" but found client is not in UploadAccepted state. Token=%d, %s=%s:%s, %s=%s"
               t.token
               "state="
               (peer_sock_state_to_str c.client_peer_sock)
               (p_init_state_to_str c.client_p_init)
               "upload_state=" (slsk_upload_state_to_str c.client_up_state)
           )
         | _ ->
           if !verbose_msg_clients
           then lprintf_nl "Error: client recv <PeerPierceFirewallReq \"F\" but is not in Connection state"
         )
       )
     end;
     (* Finally, if we do not recognize this PeerPierceFirewall,
        nor P, neither F or expired, log that and close sock *)
     if not !c_match_found then begin
        if !verbose_msg_clients then
           lprintf_nl "Warning: recv <PeerPierceFirewall but no client waiting for it (P or F) or expired, disconnecting. Token=%d"
                       t.token;
        close sock (Closed_for_error
          (Printf.sprintf "PeerPierceFirewall, P or F, message with token %d found no client waiting for it or expired"
                           t.token)
        )
     end

   | _ ->
     if !verbose_msg_clients then begin
        lprintf_nl "Error: lack of P initialization. First message from address %s expected to be PeerInitReq/PeerPierceFirewall, but was instead:"
        ip_port;
        C2C.print t
     end;
     close sock (Closed_for_error
       (Printf.sprintf "Error: lack of P initialization. First message from address %s was not PeerInitReq/PeerPierceFirewall"
                       ip_port)
     )

(* P PeerInit: to issue PeerInit for a P conn, three funcs were created
   since it might involve async tasks when peer ip is not yet known;
   - first a core func doing the core job
     (connect and set slsk established P conn) when ip:port known
   - then a wrapper for running core func as async task when
     async event (peer ip response from server) happens
   - and the entry point with all the logic, to be called from p_connect_anyhow
*)
and conn_by_peerinit_core c token =
    (* prerequisite: caller has already checked this client
       a) is not in Connection state and b) do have an ip set *)
    match c.client_addr with
    | Some (ip,port) ->
      let cc = Geoip.get_country_code_option ip in
      (*reject this direct connection if we don't want
        to bypass the max_connection parameter or is banned ip *)
      let conn_policy_nolimited = can_open_connection connection_manager in
      let conn_policy_nobanned = (match !Ip.banned (ip, cc) with
           None -> true
         | Some reason ->
             set_client_state c BlackListedHost;
             if !verbose_connect then
               lprintf_nl "%s:%d (%s) slsk peer blocked: %s"
                 (Ip.to_string ip) port 
                 (fst (Geoip.get_country_code_name cc))
                  reason;
             false 
         )
      in
      if conn_policy_nolimited && conn_policy_nobanned
      then begin
        let ctoken =
          add_pending_connection connection_manager (fun ctoken ->
              (* caller checked we are not Connected,
                 so we are either NoConnection
                 or ConnectionWaiting, later no longer valid *)
              c.client_peer_sock <- NoConnection;
              try
                if !verbose_msg_clients then begin
                  lprintf_nl "Connecting"
                end;
                connection_try c.client_connection_control;      
                let sock = connect ctoken
                    (Printf.sprintf "peer-init-P-%s-%s-%d"
                      c.client_name (Ip.to_string ip) port)
                    (Ip.to_inet_addr ip) port
                    (fun _ _ -> ())
                in
                TcpBufferedSocket.set_closer sock (fun sock close_reason ->
                  ko_peer_init_try c; close sock close_reason);
                TcpBufferedSocket.set_read_controler sock download_control;
                TcpBufferedSocket.set_write_controler sock upload_control;
                set_rtimeout sock 30.;
                let if_next_msg_len_given_by_parser_ref : int option ref =
                  ref None
                in
                let allow_1byte_opcodes = true in
                let file_tx_mode_ref = ref false in
                let c_ref = ref (Some c) in
                TcpBufferedSocket.set_reader sock (
                  soulseek_handler_generic
                    if_next_msg_len_given_by_parser_ref
                    allow_1byte_opcodes
                    (C2C.parse file_tx_mode_ref)
                    (client_to_client c_ref)
                );
                init_peer_connection sock (local_login ()) "P" token;
                c.client_addr <- Some (ip,port);
                c.client_p_init <- Some (MeSentPeerInit token);
                set_client_state c (Connected (-1));
                c.client_peer_sock <- Connection sock;
                TcpBufferedSocket.set_closer sock (fun _ close_reason ->
                  disconnect_p c close_reason
                );
                let old_conn_tries_str = (init_msgs_id_to_str c) in
                let init_msgs = ok_peer_init_try c in
                if !verbose_msg_clients then
                  lprintf_nl "Found %d pending messages for peer after connect, sending them. Client=\"%s\", state=\"%s:%s\", old_conn_tries=\"%s\""
                              (List.length init_msgs)
                              c.client_name
                              (peer_sock_state_to_str c.client_peer_sock)
                              (p_init_state_to_str c.client_p_init)
                              old_conn_tries_str;
                List.iter (fun msg -> client_send sock msg) init_msgs;
                check_client_country_code c;
                client_must_update (as_client c.client_client)
              with e ->
                  if !verbose_connect then
                  lprintf_nl "Exception while connecting to client. Client=\"%s\", reason=\"%s\""
                              c.client_name (Printexc2.to_string e);
                  ko_peer_init_try c
          ) in
        c.client_peer_sock <- ConnectionWaiting ctoken
        end
      else begin
        if !verbose_connect
        then lprintf_nl "Discarded connetion before >PeerPierceFirewall. Client=\"%s\" (%s:%d), connection_policy_checks=\"limited_conn=%b, banned_ip=%b\""
                         c.client_name (Ip.to_string ip) port
                         (not conn_policy_nolimited) (not conn_policy_nobanned);
        ko_peer_init_try c
      end
    | _ -> () (* checked by caller, should not happen *)


and async_task_conn_peerinit c token (task : slsk_async_task) =
  (* prerequisite: task creator had already checked this client
     was not connected already when pushed this async task *)
  if c.client_init_msgs_id <> None then begin
    (match c.client_peer_sock with
    | Connection sock -> (* unlikely *)
      (match c.client_p_init with
      | Some (MeSentPeerInit stored_token) ->
        if !verbose_msg_clients
        then lprintf_nl "Peer found already \"P\" connected by PeerInit. We assume pending async messages if any have been sent already. Client=\"%s\""
                         c.client_name;
        ko_peer_init_try c
      | _ ->
        let init_msgs = ok_peer_init_try c in
        if !verbose_msg_clients
        then lprintf_nl "Peer found already \"P\" connected by \"%s\" while trying PeerInit async; sending %d pending init_msgs. Client=\"%s\""
               (p_init_state_to_str c.client_p_init)
               (List.length init_msgs)
               c.client_name;
        List.iter (fun msg -> client_send sock msg) init_msgs
      )
    | ConnectionWaiting _ ->
      (* due to previous checks, to reach this case would be unexpected/buggy *)
      if !verbose_msg_clients
      then lprintf_nl "Could not async try to \"P\" connect peer: connection already queued, too many conns or low max_opened_connections limit?. Client=\"%s\""
           c.client_name;
      ko_peer_init_try c
    | NoConnection ->
      (match c.client_addr with
      | None -> 
          (* we reach this if task processed due to timeout
             plus ip:port was never resolved, and so set, before *)
          if !verbose_msg_clients
          then lprintf_nl "Warning, no address for client after GetPeerAddress. Client=\"%s\""
               c.client_name;
          ko_peer_init_try c
      | Some (ip,port) ->
        try
          conn_by_peerinit_core c token
        with e ->
          ko_peer_init_try c;
          raise e
      )
    )
  end


and conn_by_peerinit c token =
  (* prerequisite: caller already checked c is in NoConnection state,
     and c.client_init_msgs_id tuple is set *)
    if !verbose_msg_clients
    then lprintf_nl "P-connect-anyhow (1st, try PeerInit). Client=\"%s\", token=%d"
      c.client_name token;

    if !connected_servers = [] then begin
      if c.client_addr = None
      then begin
          if !verbose_msg_clients
          then lprintf_nl "Warning, no servers connected and no prvious ip:port set, discarding >PeerInit. Client=\"%s\""
                 c.client_name;
          ko_connect_to_peer_try c
        end
      else begin
        if !verbose_msg_clients
        then lprintf_nl "Warning, no servers connected, reusing last client ip:port set. Client=\"%s\""
               c.client_name;
        conn_by_peerinit_core c token
      end
    end else begin
      let servers_for_resolving_addr = ref String.empty in
      List.map (fun s -> do_if_connected s.server_sock (fun _ ->
          servers_for_resolving_addr :=
             !servers_for_resolving_addr
           ^ (if !servers_for_resolving_addr = String.empty
              then String.empty else ", ")
           ^ (Printf.sprintf "%s (%s:%d)"
              s.server_name (Ip.string_of_addr s.server_addr) s.server_port)
        )
      ) !connected_servers;
      (* Avoid creating an async task per server, create one: *)
      let timeout =
        (BasicSocket.current_time ()
        +.
        get_peer_address_response_reception_timeout)
      in
      let retry = 0 in
      let id = c.client_name in
      let f = (async_task_conn_peerinit c token) in
      (try
        add_async_task
          c (PeerInitAfterPeerAddrResolv (id, Some f)) timeout retry None;
        c.client_async_tasks_enabler := true
      (* This case would be unexpected, since we removed old ones *)
      with ExitWithTask task ->
        remove_async_task c task;
        add_async_task
          c (PeerInitAfterPeerAddrResolv (id, Some f)) timeout retry None;
        c.client_async_tasks_enabler := true
      );
      if !verbose_msg_servers then
         lprintf_nl "Resolve peer addr for PeerInit. Client=\"%s\", servers=\"%s\""
                     c.client_name !servers_for_resolving_addr;
      List.iter (fun s ->
        do_if_connected s.server_sock (fun sock ->
          server_send sock (C2S.GetPeerAddressReq c.client_name)
        )
      ) !connected_servers
    end

(* P ConnectToPeer init; another 3 funcs:
   core that send ConnToPeer, async task and caller *)
and conn_by_connect2peer_core c token =
    (* prerrequisites: caller already checked we are connected to one or more servers *)
    let conn_to_peer_msg = C2S.ConnectToPeerReq {
        token     = token;
        name      = c.client_name;
        conn_type = "P";
    } in
    reset_servers_trying_init c;
    List.iter ( fun s ->
      do_if_connected s.server_sock (fun sock ->
        if !verbose_msg_servers
        then lprintf_nl "P-connect-anyhow (2nd, try ConnToPeer). Client=\"%s\", token=%d, server=\"%s\""
             c.client_name token s.server_name;
        server_send sock conn_to_peer_msg;
        ignore (incr_servers_trying_init c)
      )
    ) !connected_servers

and async_task_conn_conn2peer c token (task : slsk_async_task) =
    (* only run init_msgs if peer ends being connected
       due to this ConnectToPeer+token request;
       this also solves the problem of this async task
       running when timeout - e.g. even if
       CantConnect was received from server -,
       since it will not do anything in that case *)
    if c.client_init_msgs_id <> None then begin
      (match c.client_p_init with
      | Some MeSentConnectToPeer stored_token ->
        if stored_token = token
        then begin
          (match c.client_peer_sock with
          | Connection sock -> 
            try 
              let init_msgs = ok_connect_to_peer_try c in
              List.iter (fun msg -> client_send sock msg) init_msgs
            with _ -> ko_connect_to_peer_try c
          | _ -> ko_connect_to_peer_try c
          )
          end
        else ko_connect_to_peer_try c
      | _ -> ko_connect_to_peer_try c
      )
    end

and conn_by_connect2peer c token =
    (* below will remain there while client is not Connected
       until peer connenct back, whatever happens first *)
    c.client_p_init <- Some (MeSentConnectToPeerWaiting token);
                                                                   
    if !connected_servers = []
    then ko_connect_to_peer_try c
    else begin
      let timeout =
        (BasicSocket.current_time ()
        +.
        connect_to_peer_response_reception_timeout )
      in
      let retry = 0 in
      let id = c.client_name in
      let f = async_task_conn_conn2peer c token in
      (try
        add_async_task
          c (ClientSendMsgsAfterConnectToPeer (id, Some f)) timeout retry None;
        c.client_async_tasks_enabler := true
      (* this would be unexpected, since we removed old ones *)
      with ExitWithTask task ->
        remove_async_task c task;
        add_async_task
          c (ClientSendMsgsAfterConnectToPeer (id, Some f)) timeout retry None;
        c.client_async_tasks_enabler := true
      );
      (* Once async task is run, sent ConnectToPeer to servers *)
      try
        conn_by_connect2peer_core c token
      with _ -> ko_connect_to_peer_try c
    end

and p_connect_anyhow c ?(opt_token:int option=None) init_msgs =
    (* This high level func encapsulates the complexity of getting done a
       connection to a peer anyhow:
       1. If peer state is Connected: just send messages (if any given),
          otherwise:
       2. check if c.client_init_msgs_id set, case where we can assure that
          there is a PeerInit/ConnToPeer/Both conn tries in progress,
          so just add new msgs if any to queue by init_msgs id
       3. otherwise (if not in Connection state AND client_init_msgs_id
          is None), remove any still running async tasks,
          then create a new init_msgs id and:
       3.1 do a PeerInit try by creating a PeerInit async task
           for it unless not in NoConnection state
           - the above statement is derived from these facts:
             - if Connection, init_msgs have been sent directly in 1
             - if ConnWaiting, init_msgs have been added in 2 to init_msgs id,
               queue that is set since there is a try in advanced
               progress - after resolved peer IP - already
             - if NonConnection but there is a PeerInit async task not yet
               expired, then there is a init_msgs id related to it so init_msgs
               have been added in step 2
       3.2 do a Conn2Peer try by creating a ConnToPeer async task unless not in
           NoConnection state
           - the above statement is derived from these two facts:
             - if Connection, init_msgs have been sent directly in 1
             - if NoConnection - or ConnWaiting, since for a connection not
               initiated by us but received in listening port that is
               equivalent to NoConnection - if there is still a ConnToPeer
               async task not yet expired, then there is a init_msgs id
               related to it so init_msgs have been added in step 2
             - note: receiving a CantConn should remove related async task if
                     exists, so nothing adds init_msgs to it during its life?
                     no: since c2c.PeerPierceFw checks p_init, it will have same
                     effect (not sending anything) and nothing is lost since
                     those messages are also in PeerInit try.
       Above shows that c.client_init_msgs_id reflects the overall state of
       the tries progress; to achieve that at any moment:
       - if any of the two try modes reach its end and can set Connected,
         c.client_p_sock and c.client_p_init guide on sending init_msgs or
         not and unsetting the init_msgs id
       - if a try gets stopped half way, each situation where that happens
         has to notify about by setting to false the corresponding boolean in
         c.client_init_msgs_id tuple, and if both have failed,
         c.client_init_msgs_id is unset (set to None); situations where a
         conn try gets stopped could be:
         - PeerInit related:
           - no ip after GetPeerAddress (async task function)
           - or conn disconnects (set_closer function)
           - ...
         - ConnToPeer related:
           - no server conn
           - or CantConnect received
             (client_to_server function, handler of CantConnectToPeer)
           - ...

       As a result of all said, we can just call this func
       passing init_msgs to deliver them to the peer anyhow,
       and all complexity should happen under the scene.
    *)

    (* 1. if already P connected, just send init_msgs,
       otherwise deal with direct (PeerInit) and indirect (ConnToPeer) tries *)
    (match c.client_peer_sock with
    | Connection sock -> 
      if !verbose_msg_clients
      then lprintf_nl "Already connected, anyhow P init try discarded then.%s Client=\"%s\", state=\"%s:%s\""
           (if init_msgs = []
            then ""
            else Printf.sprintf " Sending %d messages from this call." (List.length init_msgs)
           )
           c.client_name
           (peer_sock_state_to_str c.client_peer_sock)
           (p_init_state_to_str c.client_p_init);
      List.iter (fun msg -> client_send sock msg) init_msgs
    | _ ->
      let token =
        match opt_token with
        | Some token -> token
        | None ->
          incr requests;
          !requests
      in
      (match c.client_init_msgs_id with
      | Some ((id_name,id_idx), _, _) ->
    (*  2. if there is a try in progress, just add this call messages to the
           related queue instead. note: c.client_init_msgs_id
           - remains having a value set while none of the async tasks
             yet trying to connect and send the init_msgs have achieved
             to do that;
           - while is set to None while one of the tries connects,
             specifically right before init_msgs are sent.
             That might still leave the other async task
             still alive but either:
             - before adding a new try async task,
               any previously present one will be removed
             - for old running ones, it is coded so will not change anything
               (will detect client is in Connection state and if
               c.client_init_msgs_id has been set to None already)
    *)
        if !verbose_msg_clients
        then lprintf_nl "Appending %d messages from this call, %s P connect tries still in progress. Client=\"%s\", state=\"%s:%s\""
                         (List.length init_msgs)
                         (init_msgs_id_to_str c)
                         c.client_name
                         (peer_sock_state_to_str c.client_peer_sock)
                         (p_init_state_to_str c.client_p_init);
        update_pending_init_msgs_append (id_name,id_idx) init_msgs
      | None ->
        (match c.client_peer_sock with
        | Connection _ | ConnectionWaiting _ ->
          (* Above already dealt with these cases in 1. and 2. resp *)
          ()
        | NoConnection ->
          (* Remove any still alive async task and
             set a new init_msgs_id for these new connection tries
          *)
          remove_async_task_by_id c (
            ClientSendMsgsAfterConnectToPeer (c.client_name, None)
          );
          remove_async_task_by_id c (
            PeerInitAfterPeerAddrResolv      (c.client_name, None)
          );
          let init_msgs_id = (c.client_name, next_pending_init_msgs_idx ()) in
          c.client_init_msgs_id <- Some (init_msgs_id, false, false);
          add_pending_init_msgs init_msgs_id init_msgs;
          (* Finally P conn. Try both, PeerInit and (reverse) ConnectToPeer: *)
    (*       3. Try PeerInit after GetPeerAddress async task *)
          if c.client_init_msgs_id <> None then begin
            (* PeerInit token is apparently always 0, but ignored anyway *)
            conn_by_peerinit c 0
          end;
    (*       4. Try ConnectToPeer async task in parallel *)
          (* if yet not done delivering init_msgs, try: *)
          if c.client_init_msgs_id <> None then begin
            conn_by_connect2peer c token
          end
        )
      )
    )


(* F PeerInit: connect to peer for uploading to it *)

let slsk_upload c nbytes =
  (* CommonUploads.client_can_upload will periodically call this
     via SlskInteractive.client_ops.client_can_upload to upload
     a limited amount of bytes to the client each time
  *)
  match c.client_up_state with
  | Uploading (token,sh,peer_sh_name,sock) ->
    (try
        if (nbytes > 0)
        (* This proves FileOffset has been received first *)
        && c.client_up_pos >= Int64.zero
        && can_write_len sock nbytes
        then begin
          (* count_filerequest c; TODO not yet implemented in slsk *)

          (* Read file bits and write to socket *)
          let rlen =
            int64_min_int (c.client_up_endpos -- c.client_up_pos) nbytes
          in
          (* This takes rlen from streaming_left,
             an upload value set when you change max_hard_upload_rate *)
          CommonUploads.consume_bandwidth rlen;
          let upload_buffer = String.create rlen in

          let file_fd =
            (match c.client_up_file with
            | Some file_ro -> file_fd file_ro
            | None -> failwith (Printf.sprintf
              "Error: upload file not set in client_up_file, so I can not upload its content. Client=\"%s\", shared=\"%s\""
              c.client_name
              (shared_codedname (as_shared sh.shared_impl))
              )
            )
          in
          Unix32.read file_fd c.client_up_pos upload_buffer 0 rlen;
          TcpBufferedSocket.write sock upload_buffer 0 rlen;

          let uploaded = Int64.of_int rlen in
          (* Client ul plus offset *)
          c.client_up_pos <- c.client_up_pos ++ uploaded;
          (* Client ul session/total: global net; global country *)
          count_upload c uploaded;
          client_must_update (as_client c.client_client);

          let orig_filepath = (shared_fullname (as_shared sh.shared_impl)) in
          let filesize = shared_size (as_shared sh.shared_impl) in
          let file_opt = find_file c.client_name orig_filepath filesize in
          (match file_opt with
          | None -> ()
          | Some file ->
            file.file_uploaded <- file.file_uploaded ++ uploaded;
            file.file_session_uploaded <- file.file_session_uploaded ++ uploaded;
            file_must_update file
          );

          rate_update c.client_up_rate  ~amount:uploaded;

          sh.shared_impl.impl_shared_uploaded <-
            sh.shared_impl.impl_shared_uploaded ++ uploaded;
          shared_must_update (as_shared sh.shared_impl);

          (* Close and release slots, or put again in fifo queue *)
          if c.client_up_pos = c.client_up_endpos then begin
            if !verbose_upload
            then lprintf_nl "Finished uploading to %s" (clients_username c);
            set_refill sock (fun _ -> () );
            (* Set NoSlot, remove from uploaders intmap; inform GUI *)
            set_client_has_a_slot (as_client c.client_client) NoSlot;
            reset_client_upload c;
            List.iter ( fun s ->
              do_if_connected s.server_sock (fun sock ->
                let speed = rate_get c.client_up_rate in
                let file_name =
                  match c.client_up_file with
                  | Some f -> file_best_name (as_file f.file_file)
                  |None -> ""
                in
                if !verbose_msg_servers then
                lprintf_nl "Sending >UploadSpeed to server for finished upload. Server=%s, share=%s, speed=%Ld B/s"
                            s.server_name
                            (shared_codedname (as_shared sh.shared_impl))
                            speed;
                average_upload_speed =:= speed;
                server_send sock (
                  C2S.SendUploadSpeedReq { speed = Int64.to_int speed; }
                )
              )
            ) !connected_servers
          end else begin
            (* Puts in fifo queue again if ul not completed yet *)
            client_enter_upload_queue (as_client c.client_client)
          end
        end else begin (* HMMM Is it ok to bang this line over and over again ? *)
            client_enter_upload_queue (as_client c.client_client)
        end
    with e ->
      if !verbose_upload
      then lprintf_nl "Exception (%s) in upload" (Printexc2.to_string e);
      (* TODO implement this new_client_error
         func following the one in DC network *)
      (* new_client_error c UploadError *)
    )
  | _ -> () (* TODO anything else here? *)



(* Connect to peer due to its request to do so we received via the server;
   the message contained what type of conn this is for:
   - P conn, case where reader is client_to_client func
   - F conn, case where this is us downloading from peer
     while being behind a fw so we have to setup the dl
     and set Download.download_reader as sock reader
*)
let connect_pierced c ip port token conn_type s =
    (* prerequisite: if P conn_type, caller checks if c is already connected
       or connectionwaiting, case when it avoids the call *)
    let cc = Geoip.get_country_code_option ip in
    (*Reject this indirect connection if we don't want
      to bypass the max_connection parameter or is banned ip *)
    let conn_policy_nolimited = can_open_connection connection_manager in
    let conn_policy_nobanned = (match !Ip.banned (ip, cc) with
         None -> true
       | Some reason ->
         set_client_state c BlackListedHost;
           if !verbose_connect then
             lprintf_nl "%s:%d (%s) slsk peer blocked: %s"
               (Ip.to_string ip) port 
               (fst (Geoip.get_country_code_name cc)) 
                reason;
           false
      )
    in
    if conn_policy_nolimited && conn_policy_nobanned
    then
      begin
        let ctoken = add_pending_connection connection_manager (fun ctoken ->
          (* ConnectionWaiting no longer valid once here,
             so set NoConnection instead *)
          (match conn_type with
            | "P" ->  (match c.client_peer_sock with
                       | ConnectionWaiting _ -> c.client_peer_sock <- NoConnection
                       | _ -> ()
                       )
            | _ -> ()
          );
          try
            if !verbose_msg_clients then begin
                lprintf_nl "Sending >PeerPierceFirewall \"%s\". Client=\"%s\" (%s:%d), token=%d"
                            conn_type c.client_name (Ip.to_string ip) port token;
            end;
            connection_try c.client_connection_control;
            let sock = connect
                ctoken
                (Printf.sprintf "peer-piercing-%s-%s-%s-%d"
                 conn_type
                 c.client_name
                 (Ip.to_string ip)
                 port
                )
                (Ip.to_inet_addr ip) port
                (fun _ _ -> ())
            in
            TcpBufferedSocket.set_read_controler sock download_control;
            TcpBufferedSocket.set_write_controler sock upload_control;
            set_rtimeout sock 30.;
            (match conn_type with
            | "P" ->
              (* We override it below in the same func; futile? *)
              set_closer sock (fun sock reason -> close sock reason);
              let if_next_msg_len_given_by_parser_ref : int option ref =
                ref None
              in
              let allow_1byte_opcodes = true in
              let file_tx_mode_ref = ref false in
              let c_ref = ref (Some c) in
              TcpBufferedSocket.set_reader sock (
                soulseek_handler_generic
                  if_next_msg_len_given_by_parser_ref
                  allow_1byte_opcodes
                  (C2C.parse file_tx_mode_ref)
                  (client_to_client c_ref)
              );
              (try
                init_pierced_connection sock token;
                c.client_addr <- Some (ip,port);
                c.client_p_init <- Some (MeRecvConnectToPeer token);
                set_client_state c (Connected (-1));
                c.client_peer_sock <- Connection sock;
                set_closer sock (fun _ close_reason ->
                  disconnect_p c close_reason
                );
                check_client_country_code c;
                client_must_update (as_client c.client_client)
              with e -> lprintf_nl "Error sending PeerPierceFirewall after tcp connecting. Client=\"%s\", token=%d, reason=\"%s\""
                        c.client_name token (Printexc2.to_string e)
              )
            | "F" ->
              (* real closer will be set later, once the other end sends
                 FileTransferInit and we handle it and call f_conn_dl_setup func,
                 that sets closer as CommonDownloads.disconnect_download (functored)
                 that close sock plus calls SlskClients.Download.client_disconnected *)
              set_closer sock (fun sock close_reason ->
                close sock (Closed_for_error
                  (Printf.sprintf "PeerPierceFirewall F connection try finished before creating new download. Reason=\"%s\""
                   (string_of_reason close_reason)
                  )
                )
              );
              c.client_f_socks <-
                 c.client_f_socks
                 @
                 [(token, BasicSocket.current_time (), Some sock)];
              (* 4 bytes is the FileTransferInit token expected *)
              let if_next_msg_len_given_by_parser_ref : int option ref =
                ref (Some 4)
              in
              let allow_1byte_opcodes = false in
              let c_ref = ref (Some c) in
              TcpBufferedSocket.set_reader sock (
                soulseek_handler_generic
                  if_next_msg_len_given_by_parser_ref
                  allow_1byte_opcodes
                  (* Below func seems enough as parser
                     in the particular case of FileTransferInit:
                     op int is, in this case, the token value
                     since FileTransferInit has no opcode
                     in front but straight an int representing a token;
                     data is empty *)
                  (fun
                     if_next_msg_len_given_by_parser_ref
                     (op:int)
                     (data:string)
                     ->
                     (* Will make no effect since parser is changed while
                        handling FileTransferInit *)
                     if_next_msg_len_given_by_parser_ref := None;
                     C2C.FileTransferInitReq {token = op;}
                  )
                  (client_to_client c_ref)
              );
              init_pierced_connection sock token
            | _ -> if !verbose_msg_clients then
                   lprintf_nl "conn_type \"%s\" not recognized while processing ConnectToPeer. Client=\"%s\""
                     conn_type c.client_name
            )
          with e ->
            if !verbose_msg_clients then
              lprintf_nl "Sending >PeerPierceFirewall \"%s\" failed, notifying requestor server. Client=\"%s\", reason=\"%s\", server=%s, token=%d"
                          conn_type c.client_name
                          (Printexc2.to_string e)
                          s.server_name
                          token;
            do_if_connected s.server_sock (fun serversock ->
              server_send serversock (
                C2S.CantConnectToPeerReq {token=token; user=(Some c.client_name);}
              )
            )
        ) in
        match conn_type with
        | "P" -> c.client_peer_sock <- ConnectionWaiting ctoken
        | _ -> ()
      end
    else
      begin
        if !verbose_msg_clients then
          lprintf_nl "Sending >PeerPierceFirewall \"%s\" failed due to connection not allowed, notifying requestor server. Client=\"%s\", reason=\"%s%s%s\", server=%s, token=%d"
                      conn_type c.client_name
                      (if (not conn_policy_nolimited)
                       then "conn_limit_reached" else "")
                      (if (not conn_policy_nolimited)
                       && (not conn_policy_nobanned)
                       then " + " else ""
                      )
                      (if (not conn_policy_nobanned)
                       then "ip_banned" else "")
                      s.server_name
                      token;
        do_if_connected s.server_sock (fun serversock ->
          server_send serversock (
            C2S.CantConnectToPeerReq {token=token; user=(Some c.client_name);}
          )
        )
      end

let listen () =
  try
    let ssock = TcpServerSocket.create "soulseek-listening-port-for-peers" 
        (Ip.to_inet_addr !!client_bind_addr)
        !!slsk_port
        (fun ssock event ->
          match event with
          | TcpServerSocket.CONNECTION (fd, Unix.ADDR_INET(from_ip, from_port)) ->
            let ip = (Ip.of_inet_addr from_ip) in
            if !verbose_sources > 1 then
              lprintf_nl "Connection received from %s:%d\n%s"
                (Ip.to_string (Ip.of_inet_addr from_ip)) from_port
                  "*********** __CONNECTION RECV__ ***********\n";
            let cc = Geoip.get_country_code_option ip in
            (*Reject this connection if we don't want
              to bypass the max_connection parameter or ip banned
            *)
            let conn_policy_nolimited = can_open_connection connection_manager
            in
            let conn_policy_nobanned = (match !Ip.banned (ip, cc) with
                 None -> true
               | Some reason ->
                   if !verbose_connect then
                     lprintf_nl "%s:%d (%s) slsk peer blocked: %s"
                       (Ip.to_string ip) from_port
                       (fst (Geoip.get_country_code_name cc))
                       reason;
                   false
               )
            in
            if conn_policy_nolimited && conn_policy_nobanned
            then
              begin
                let token = create_token connection_manager in
                let tBS_sock_name =
                  (Printf.sprintf "peer-%s-%d-conn-to-our-listening-port"
                                   (Ip.to_string ip) from_port)
                in
                let sock = TcpBufferedSocket.create token
                    tBS_sock_name
                    fd
                    (fun sock event -> 
                     match event with
                        BASIC_EVENT RTIMEOUT -> close sock Closed_for_timeout
                      | BASIC_EVENT LTIMEOUT -> close sock Closed_for_lifetime
                      | _ -> ()
                      (*
                      | BASIC_EVENT event ->
                        if !verbose_msg_clients
                        then lprintf "sock %s event at recv conn: %s\n"
                                     (match (Unix.getpeername fd) with
                                      | Unix.ADDR_INET (ip, port) ->
                                        Printf.sprintf "%s:%d"
                                        (Unix.string_of_inet_addr ip) port
                                      | _ -> ""
                                     )
                                     (string_of_basic_event event)
                      | BUFFER_OVERFLOW ->
                        if !verbose_msg_clients
                        then lprintf "sock %s BUFFER_OVERFLOW event at recv conn: %s\n"
                                      tBS_sock_name
                                      (match (Unix.getpeername fd) with
                                       | Unix.ADDR_INET (ip, port) ->
                                         Printf.sprintf "%s:%d"
                                         (Unix.string_of_inet_addr ip) port
                                       | _ -> "")
                      | READ_DONE n ->
                        if !verbose_msg_clients
                        then lprintf "sock %s READ_DONE %d at recv conn: %s\n"
                                      tBS_sock_name
                                      n
                                      (match (Unix.getpeername fd) with
                                       | Unix.ADDR_INET (ip, port) ->
                                         Printf.sprintf "%s:%d"
                                           (Unix.string_of_inet_addr ip) port
                                       | _ -> "")
                      *)
                  )
                in
                TcpBufferedSocket.set_read_controler sock download_control;
                TcpBufferedSocket.set_write_controler sock upload_control;
                let c_ref = ref None in
                (* we will just override below assigned func
                   when socket is assigned to a client *)
                TcpBufferedSocket.set_closer sock (fun sock close_reason ->
                    match !c_ref with
                    | None -> 
                        let ip,port,_,_ = ip_port_from_sock sock in
                        let ip_port = Printf.sprintf "%s:%s" ip port in
                        if !verbose then begin
                          lprintf_nl "Disconnection before client is known. Client=\"%s\", reason=\"%s\""
                          ip_port (string_of_reason close_reason);
                        end;
                        close sock close_reason
                    | _ -> ()
                );
                let if_next_msg_len_given_by_parser_ref : int option ref =
                  ref None
                in
                let allow_1byte_opcodes = true in
                let file_tx_mode_ref = ref false in
                TcpBufferedSocket.set_reader sock (
                  (soulseek_handler_generic
                    if_next_msg_len_given_by_parser_ref
                    allow_1byte_opcodes
                    (C2C.parse file_tx_mode_ref)
                    (client_to_client c_ref))
                );
                TcpBufferedSocket.set_rtimeout sock 30.;
              end
            else begin
              if !verbose_connect
              then lprintf_nl "Connection to us rejected. Address=%s:%d connection_policy_checks=\"limited_conn=%b, banned_ip=%b\""
                               (Ip.to_string (Ip.of_inet_addr from_ip))
                               from_port
                               (not conn_policy_nolimited)
                               (not conn_policy_nobanned);
              Unix.close fd (*close incoming socket fd if can't open new conn*)
            end
          | TcpServerSocket.BASIC_EVENT event ->
            if !verbose_msg_clients
            then lprintf "Non conn event at listening port: %s\n"
                          (string_of_basic_event event)
          | _ ->
            if !verbose_msg_clients
            then lprintf "Non conn event, non basic event at listening port\n"
      )
    in
    listen_sock := Some ssock;
    ()
  with e ->
      lprintf_nl "Exception while initializing soulseek listening port: port=%d, reason=\"%s\""
        !!slsk_port (Printexc2.to_string e)
