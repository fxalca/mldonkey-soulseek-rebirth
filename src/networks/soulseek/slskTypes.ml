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

open Md4

open CommonTypes
open TcpBufferedSocket

type server = {
    server_server: server CommonServer.server_impl;
    mutable server_name : string;
    mutable server_addr : Ip.addr;
    mutable server_info : string;      
    (* Slsk network does not reporte this;
       at max, it reports nuserspriv value: *)
    mutable server_nusers : int64;
    (* Part of nusers that are payers (aka privileged) in slsk net *)
    mutable server_nuserspriv : int64;
    mutable server_nrooms: int64;
    server_connection_control : CommonTypes.connection_control;
    mutable server_sock : tcp_connection;
    mutable server_port : int;
    mutable server_nick : int;
    mutable server_last_nick : string;
    mutable server_search : search option;
    mutable server_search_timeout : float;
    (* Not bulk reported, so if any I can just add here the ones I contact with *)
    mutable server_users : user list;
    (* Reported, but probably there are other ways of checking
       if a user is priv than bulk storing this *)
    (*mutable server_userspriv : user list; *)
  }
  
and room = {
    room_room: room CommonRoom.room_impl;
    room_name : string;
    mutable room_users : user list;
    mutable room_nusers : int;
    mutable room_messages : (int * room_message) list;
    (* do we miss an owner field or similar nowadays? *)
  }

  (*
and result = {
    result_result : result CommonResult.result_impl;
    result_name : string;
    result_size : int64;
    mutable result_sources : (user * string) list;
  }
*)
  
and user = {
    user_user : user CommonUser.user_impl; 
    user_nick : string;
    mutable user_rooms : room list;
  }

and file = {
    file_file : file CommonFile.file_impl;
    file_id : Md4.t;
    mutable file_clients : client list;
    (* c.client_name * orig codedname of this file client side *)
    mutable file_assocs_client_orig_filepath : ( string * string ) list;
    mutable file_swarmer : CommonSwarming.t option;
    (* There is also a file_impl.file_downloaded,
       but to express position while being dl *)
    mutable file_uploaded : int64;
    (* Not used in op_file_info; leave it? *)
    mutable file_session_uploaded : int64;
    (* Not used in op_file_info; leave it? *)
    mutable file_session_downloaded : int64;
    mutable file_shared : CommonUploads.shared_file option;
  }

and slsk_p_initialization =
    | MeSentPeerInit of int
    | MeSentConnectToPeerWaiting of int
    | MeSentConnectToPeer of int
    | MeRecvPeerInit of int
    | MeRecvConnectToPeer of int

and slsk_upload_state =
    | UploadIdle
    | UploadsQueued
    (* Token, sh, peer sh name, cur time *)
    | UploadWaiting  of (int * CommonUploads.shared_file * string * float)
    (* Token, sh, peer sh name *)
    | UploadAccepted of (int * CommonUploads.shared_file * string )
    (* Token, sh, peer sh name, F socket
       Note: "peer sh name" refers to how peer calls our share,
       it coincides with the sh name (e.g. shared_codedname sh)
       except by path separator differencies that this
       var tries to capture then
    *)
    | Uploading      of (int * CommonUploads.shared_file * string * TcpBufferedSocket.t )

and slsk_async_task_type =
    (* Each one has an id and an optional func;
       the id plus None func is used in select etc,
       while id plus Some func is used to set *)
    | Dummy of (string * (unit->unit) option )
    | PeerInitAfterPeerAddrResolv      of ( string *
                                            (slsk_async_task -> unit ) option
                                          )
    | ClientSendMsgsAfterConnectToPeer of ( string *
                                            ( slsk_async_task -> unit ) option
                                          )
    | UploadAfterPReconnect            of ( (string * int) *
                                            ( slsk_async_task -> unit ) option
                                          )

and slsk_async_task =
    { (* Each time client_async_tasks_handler func run,
         it checks this value at the head of the async tasks queue *)
      mutable timeout   : float;
      (* Could be used to re-enqueue after a timeout *)
      mutable retry     : int;
      task              : slsk_async_task_type;
      (* Not used yet *)
      args_id           : (string * int) option;
    }

and rate = {
    mutable ratesince : Int64.t;
    mutable lasttime : Int64.t;
    mutable rate : Int64.t;
  }

and client = {
    client_client : client CommonClient.client_impl;
    client_name : string;
    mutable client_addr : (Ip.t * int) option;
    mutable client_country_code : int option;
    (* If P connected, would contain the sock,
       either after sending PeerInit or receiving PeerPierceFirewall *)
    mutable client_peer_sock : tcp_connection;
    (* Describes how the state of the slsk P connection was reached,
       and associated token *)
    mutable client_p_init : slsk_p_initialization option;
    (* How many servers we sent a ConnectToPeer msg
       while trying to init a P conn to this peer *)
    mutable client_nservers_trying_init : (int*int);
    (* In client_init_msgs_id
       - string*int represents an "id" for the messages
         to send in this connection try (queued while carrying it out); when
         connected, all are sent and subsequent ones don't need to be queued
       - 1st bool represents if conn try to this peer
         via PeerInit (direct) finished
       - 2nd bool represents if conn try to this peer
         via ConnectToPeer (indirect) finished *)
    mutable client_init_msgs_id : ((string*int)*bool*bool) option;
    mutable client_async_tasks : slsk_async_task list;
    mutable client_async_tasks_enabler : bool ref;
    (* String is the name used by peer to request our share *)
    mutable client_up_requests : (CommonUploads.shared_file*string) Fifo.t;
    mutable client_up_state : slsk_upload_state;
    mutable client_up_pos : int64;
    mutable client_up_endpos: int64;
    mutable client_up_timeout_enabler : bool ref;
    mutable client_up_file : file option;
    mutable client_up_rate : rate;
    mutable client_session_uploaded : int64;
    mutable client_total_uploaded : int64;
    (* Aka client files: dl remains registered while it is in
       client_down_requested or client_down_active;
       string is the file name given (shared) by peer,
       e.g. "shared1\\album\\track.mp3" *)
    mutable client_down_registered : (file * string) list;
    (* Aka client requests: registered being requested,
       will be removed from here when moved to client_down_active;
       see SlskServers.ask_for_file, nowadays a dl request implies
       us sending a TransferQueueReq message to peer;
       if canceled, it will be removed from here -if found-
       and from down_registered *)
    mutable client_down_requested : (int * file) list;
    (* Aka client downloads: registered being active
       (downloading, or waiting from sources);
       once here, it is removed from down_requested but not down_registered;
       if download finished or cancelled,
       it will be removed from here and down_registered *)
    mutable client_down_actives : (file, client) CommonDownloads.Basic.download list;
    mutable client_session_downloaded : int64;
    mutable client_total_downloaded : int64;
    (* Tuples token, timestamp and its sock for all F related connections:
       all PeerInit F or ConnectToPeer F fulfilled petitions
       petitions to this peer (UL) or the other way around (DL).
       TODO code still depends on this, substitute it and clean? *)
    mutable client_f_socks : (int * float * TcpBufferedSocket.t option) list;
    client_connection_control : CommonTypes.connection_control;
    mutable server_of_last_priv_msg  : server option;
    mutable client_all_files : (string * result) list option;
    mutable client_receiving : int64;
    mutable client_user : user;
  }

type tx_rejection_reason =
     | Banned
     | Cancelled 
     | Complete 
     | FileNotShared 
     | FileReadError
     | PendingShutdown 
     | Queued 
     | TooManyFiles 
     | TooManyMegabytes
     | Unknown of string

(* I define this type in SlskClients to simplify dependencies

type slsk_download_stage = ...
*)


exception ExitWithServer of server
exception ExitWithClient of client
exception ExitWithTask   of slsk_async_task

exception ExitWithFileAndFilename of (file * string)
exception ExitWithTokenAndFile    of (int  * file)
