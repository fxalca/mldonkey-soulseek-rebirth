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


open AnyEndian

open Printf2
open CommonOptions
open TcpBufferedSocket
open LittleEndian
open SlskTypes
open CommonTypes
open CommonGlobals
open Options
open SlskOptions
open SlskGlobals

let get_ip s pos =   Ip.rev (get_ip s pos)
let buf_ip buf ip = buf_ip buf (Ip.rev ip)
  
let get_string s pos =
  let len = get_int s pos in
  if len = 0 then "", pos+4 else
  String.sub s (pos+4) len, pos+4+len
  
let buf_string buf s =
  buf_int buf (String.length s);
  Buffer.add_string buf s

type user_status = {
    mutable status : int;
    avgspeed : int;
    downloadnum : int;
    something : int;
    files : int;
    dirs : int;
    mutable slotsfull : int;
  }      

let buf_user_status buf t =
  buf_int buf t.status;
  buf_int buf t.avgspeed;
  buf_int buf t.downloadnum;
  buf_int buf t.something;
  buf_int buf t.files;
  buf_int buf t.dirs;
  buf_int buf t.slotsfull

let get_int_pos s pos =
  get_int s pos, pos+4

let get_int64_pos s pos =
  get_int64 s pos, pos+8

let get_partial_user_status s pos =
  { 
    status = 0;
    avgspeed = get_int s pos;
    downloadnum = get_int s (pos+4);
    something = get_int s (pos+8);
    files = get_int s (pos+12);
    dirs = get_int s (pos+16);
    slotsfull = 0;
  }, pos + 20
  
let get_user_status s pos = (* 4 * 7 = 28 *)
  { 
    status = get_int s pos;
    avgspeed = get_int s (pos+4);
    downloadnum = get_int s (pos+8);
    something = get_int s (pos+12);
    files = get_int s (pos+16);
    dirs = get_int s (pos+20);
    slotsfull = get_int s (pos+24);
  }, pos + 28
  
let unknown msg_prefix opcode s =
  lprintf_nl "Unknown: %s opcode %d" msg_prefix opcode; 
  dump s
  
module C2S = struct
    
    let unknown_prefix = "C2S"

    module Login = struct
        (* n.b: according to nicotine/aioslsk doc
           - the md5hash parameter in the request is
             the MD5 hash of the concatenated username and password
           - the md5hash parameter in the response is
             the MD5 hash of the password
        *)
        type t = {
            username: string;
            password: string;
            version: int;
            md5ofuserandpass: string;
            minor_version: int;
          }
        
        let parse s = 
          let username, pos = get_string s 0 in
          let password, pos = get_string s pos in
          let version = get_int s pos in
          let md5ofuserandpass,pos = get_string s (pos+4) in
          let minor_version = get_int s pos in
          { username = username;
            password = password;
            version = version;
            md5ofuserandpass = md5ofuserandpass;
            minor_version = minor_version;
          }
        
        let print t =
          lprintf "C2S.Login. Username=\"%s\", password=%s, version=%d, minor=%d, md5(userandpass)=%s\n"
            t.username t.password t.version t.minor_version t.md5ofuserandpass
          
        let write buf t =
          buf_string buf t.username;
          buf_string buf t.password;
          buf_int buf t.version;
          buf_string buf t.md5ofuserandpass;
          buf_int buf t.minor_version
      
      end
    
    module SetWaitPort = struct
        type t = int
        
        let print t =
          lprintf "C2S.SetWaitPort: port=%d\n" t
          
        let write buf t =
          buf_int buf t
      
      end
    
    module UserStatus = struct
        type t = { username : string }
        
        let parse s = 
          let username,_ = get_string s 0 in
          { username = username; }
        
        let print t =
          lprintf "C2S.UserStatus: username=%s\n" t.username
          
        let write buf t =
          buf_string buf t.username
      
      end
 

    module FileSearch = struct
        type t = {
            (* no username field when C2S, sent to server *)
            id: int;
            words : string;
          }
        
        let print t = lprintf "C2S.FileSearch: id=%d, words=%s\n" t.id t.words
          
        let write buf t =
          buf_int buf t.id;
          buf_string buf t.words
      end

    module UserSearch = struct
        (* we send this to the server for specifically searching a user shares,
           but server does not send this to users, it uses FileSearch instead *)
        type t = {
            username : string;
            id: int;
            words : string;
          }

        let print t =
          lprintf "C2S.UserSearch: username=%s, id=%d, words=%s\n" t.username t.id t.words
          
        (* nowadays we only send this message and don't receive it
           (receive FileSearch) *)
        let write buf t =
          buf_string buf t.username;
          buf_int buf t.id;
          buf_string buf t.words
      end

    module RoomSearch = struct
        (* we send this to the server for specifically searching users in room
           shares, but server does not send this to users,
           it uses FileSearch instead *)
        type t = {
            room : string;
            id: int;
            words : string;
          }

        let print t =
          lprintf "C2S.RoomSearch: room==%s, id=%d, words=%s\n" t.room t.id t.words
          
        (* nowadays we only send this message and don't receive it
           (receive FileSearch) *)
        let write buf t =
          buf_string buf t.room;
          buf_int buf t.id;
          buf_string buf t.words
      end

    module ConnectToPeer = struct
        type t = {
            token : int;
            name : string;
            conn_type : string; (* e.g. "P" *)
          }
        
        let print t =
          lprintf "C2S.ConnectToPeer: conn_type=%s, name=%s, token=%d\n"
                   t.conn_type t.name t.token
        
        let write buf t =
          buf_int buf t.token;
          buf_string buf t.name;
          buf_string buf t.conn_type
    end

    module MessageUser = struct
      type t = {
        username : string;
        message  : string;
      }

      let print t = lprintf "C2S.MessageUser: username=\"%s\", message=\"%s\"\n"
                             t.username t.message

      let write buf t =
        buf_string buf t.username;
        buf_string buf t.message;

    end

    module CantConnectToPeer = struct
        (* C2S, we indicate to the server that we failed to directly
           connect to a peer while trying to fulfill its request to do so *)
        type t = {
            token : int;
            user  : string option;
        }

        let print t =
          lprintf "C2S.CantConnectToPeer: %stoken=%d\n"
            (match t.user with
               None -> ""
             | Some user -> Printf.sprintf "user=\"%s\", " user)
            t.token

        let write buf t =
          buf_int buf t.token;
          match t.user with
          | None -> ()
          | Some user -> buf_string buf user

    end

    module SharedFoldersFiles = struct
      type t = {
        ndirs : int;
        nfiles : int;
      }

      let print t = lprintf "C2S.SharedFoldersFiles: ndirs=%d, nfiles=%d\n"
                             t.ndirs t.nfiles

      let write buf t =
        buf_int buf t.ndirs;
        buf_int buf t.nfiles

      end

    module Ping = struct
      type t = unit

      let print t = lprintf "C2S.Ping.\n"

      let write buf t = ()

      end

    module SetStatus = struct

      type status =
        | Offline
        | Away
        | Online

      type t = { status : status }

      let print t =
         lprintf "C2S.SetStatus: status=%s\n"
           ( match t.status with
               Offline -> "Offline (aka 0)"
             | Away -> "Away (aka 1)"
             | Online -> "Online (aka 2)" )

      let write buf t =
         buf_int buf (match t.status with
                        Offline -> 0
                      | Away -> 1
                      | Online -> 2)
    end

    module SendUploadSpeed = struct
      (* me uploading, bytes per second *)
      type t = { speed : int }

      let print t =
          lprintf "C2S.SendUploadSpeed: speed=%d\n" t.speed

      let write buf t =
          buf_int buf t.speed
    end

    module ExcludedSearchPhrases = struct
      type t = unit
      let print t = lprintf "C2S.ExcludedSearchPhrases.\n"
      let write buf t = ()
    end

    module CheckPrivileges = struct
      type t = unit
      let parse s = ()
      let print t = lprintf "C2S.CheckPrivileges.\n"
      let write buf t = ()

    end

 
    (* C2S type: *)
    type t = 
    | LoginReq of Login.t
    | SetWaitPortReq of SetWaitPort.t
    | UserStatusReq of UserStatus.t
    | FileSearchReq of FileSearch.t
    | UserSearchReq of UserSearch.t
    | RoomSearchReq of RoomSearch.t
    | JoinRoomReq of string
    | AddUserReq of string
    | GetPeerAddressReq of string
    | MessageUserReq of MessageUser.t
    | ConnectToPeerReq of ConnectToPeer.t
    | SharedFoldersFilesReq of SharedFoldersFiles.t
    | PingReq of Ping.t
    | GetUserStatsReq of string
    | SetStatusReq of SetStatus.t
    | LeaveRoomReq of string
    | SayChatroomReq of string * string
    | SendUploadSpeedReq of SendUploadSpeed.t
    | ExcludedSearchPhrasesReq of ExcludedSearchPhrases.t
    | CheckPrivilegesReq of CheckPrivileges.t
    | CantConnectToPeerReq of CantConnectToPeer.t
    | UnknownReq of int * string
    
    let parse opcode s =
      try
        match opcode with
        | 1 (*SERVERCODE*) -> LoginReq (Login.parse s)
        | 3 (*SERVERCODE*)  -> 
            let user, _ = get_string s 0 in
            GetPeerAddressReq user
        | 5 (*SERVERCODE*)  -> 
            let user, _ = get_string s 0 in
            AddUserReq user
        | 7 -> UserStatusReq (UserStatus.parse s)
        | 13 (*SERVERCODE*)  ->
            let room, pos = get_string s 0 in
            let msg, pos = get_string s pos in
            SayChatroomReq (room, msg)
        | 14 (*SERVERCODE*)  -> 
            let room, _ = get_string s 0 in
            JoinRoomReq room
        | 15 (*SERVERCODE*)  ->             
            let room, _ = get_string s 0 in
            LeaveRoomReq room

(*        | 28 (*SERVERCODE*)  ->  *)
(* SetStatus 
            int : new status (0=offline,1=away,2=online) *)
        
(*        | 35 (*SERVERCODE*)  ->
(* SharedFoldersFiles *)
            int: folder count
              int: file count
*)        
        | 36 (*SERVERCODE*)  -> 
            let user, _ = get_string s 0 in
            GetUserStatsReq user
(*       | 60 (*SERVERCODE*)  ->
 PlaceInLineResponse 
            string: username
              int : token
              int : place
*)
            
(*        | 67 (*SERVERCODE*)  -> GlobalUserList *)
        
(*        | 68 (*SERVERCODE*)  ->
 TunneledMessage 
            string : username
              int : code
              int : token
              int : IP address
              int : port
              int : message
*)
            
(*        | 69 (*SERVERCODE*)  -> PriviledgedUsers *)

(*        | 92 (*SERVERCODE*)  -> CheckPrivileges *)
        | _ -> raise Not_found
      with
        e -> 
          lprintf "From client\n"; 
          unknown unknown_prefix opcode s;
          UnknownReq (opcode, s)

          
    let print t =
      match t with
      | LoginReq t -> Login.print t  
      | SetWaitPortReq t -> SetWaitPort.print t  
      | UserStatusReq  t -> UserStatus.print t
      | FileSearchReq t -> FileSearch.print t   
      | UserSearchReq t -> UserSearch.print t
      | RoomSearchReq t -> RoomSearch.print t
      | PingReq t -> Ping.print t
      | MessageUserReq t -> MessageUser.print t
      | GetUserStatsReq t -> 
          lprintf "C2S.GetUserStats %s\n" t
      | JoinRoomReq t -> 
          lprintf "C2S.JoinRoomReq %s\n" t
      | LeaveRoomReq t -> 
          lprintf "C2S.LeaveRoomReq %s\n" t
      | AddUserReq t -> 
          lprintf "C2S.AddUserReq %s\n" t;
      | GetPeerAddressReq t -> 
          lprintf "C2S.GetPeerAddressReq: client=\"%s\"\n" t
      | MessageUserReq t -> MessageUser.print t
      | ConnectToPeerReq t     -> ConnectToPeer.print t
      | SharedFoldersFilesReq t -> SharedFoldersFiles.print t
      | SetStatusReq t -> SetStatus.print t
      | SayChatroomReq (room, msg) -> 
          lprintf "C2S.SayChatroomReq %s: %s\n" room msg
      | SendUploadSpeedReq t -> SendUploadSpeed.print t
      | ExcludedSearchPhrasesReq t -> ExcludedSearchPhrases.print t
      | CheckPrivilegesReq t -> CheckPrivileges.print t
      | CantConnectToPeerReq t -> CantConnectToPeer.print t
      | UnknownReq (opcode, s) -> unknown unknown_prefix opcode s
          
    let write buf t =
      match t with
      | LoginReq t -> buf_int buf 1; Login.write buf t  
      | SetWaitPortReq t -> buf_int buf 2; SetWaitPort.write buf t  
      | UserStatusReq t -> buf_int buf 7; UserStatus.write buf t 
      | FileSearchReq t -> buf_int buf 26; FileSearch.write buf t  
      | UserSearchReq t -> buf_int buf 42; UserSearch.write buf t
      | RoomSearchReq t -> buf_int buf 120; RoomSearch.write buf t
      | SharedFoldersFilesReq t ->
        buf_int buf 35; SharedFoldersFiles.write buf t
      | PingReq t -> buf_int buf 32; Ping.write buf t
      | GetUserStatsReq t -> buf_int buf 36; buf_string buf t
      | JoinRoomReq t -> buf_int buf 14; buf_string buf t
      | LeaveRoomReq t -> buf_int buf 15; buf_string buf t
      | AddUserReq t -> buf_int buf 5; buf_string buf t
      | GetPeerAddressReq t -> buf_int buf 3; buf_string buf t
      | ConnectToPeerReq t  -> buf_int buf 18; ConnectToPeer.write buf t
      | MessageUserReq t    -> buf_int buf 22; MessageUser.write buf t
      | SetStatusReq t -> buf_int buf 28; SetStatus.write buf t
      | CantConnectToPeerReq t ->
        buf_int buf 1001; CantConnectToPeer.write buf t
      | SayChatroomReq (room, msg) -> 
        buf_int buf 13; buf_string buf room; buf_string buf msg
      | SendUploadSpeedReq t -> buf_int buf 121; SendUploadSpeed.write buf t
      | ExcludedSearchPhrasesReq t ->
        buf_int buf 160; ExcludedSearchPhrases.write buf t
      | CheckPrivilegesReq t -> buf_int buf 92; CheckPrivileges.write buf t
      | UnknownReq (opcode, s) -> 
        buf_int buf opcode;
        Buffer.add_string buf s
      
  end
  
module S2C = struct

    let unknown_prefix = "S2C"

    module LoginAck = struct
        type success_payload = {
          banner : string;
          ip : Ip.t;
          md5ofpass : string;
          is_slsk_supporter : bool;
        }

        type t = 
        | Success of success_payload
        | Failure of string
        
        let parse s = 
          match int_of_char s.[0] with
            1 -> 
              let banner,pos = get_string s 1 in
              let ip = get_ip s pos in
              let md5ofpass,pos = get_string s (pos+4) in
              let is_slsk_supporter = 
                  if (get_uint8 s pos) = 0 then false else true
              in
              Success {banner=banner;
                       ip=ip;
                       md5ofpass=md5ofpass;
                       is_slsk_supporter=is_slsk_supporter;}
          | _ -> 
              let reason,pos = get_string s 1 in
              Failure reason
        
        let print t =
          match t with
            Success payload ->
              lprintf "S2C.LoginAck: banner=%s, ip=%s, md5(pass)=%s, supporter=%B\n"
                      payload.banner (Ip.to_string payload.ip) payload.md5ofpass
                      payload.is_slsk_supporter
          | Failure reason ->
              lprintf "S2C.LoginFailure: reason=%s\n" reason
        
        (* TODO any use of the below func here?, this is a S2C only message *)
        let write buf t =
          match t with
            Success payload ->
              buf_int8 buf 1;
              buf_string buf payload.banner;
              buf_ip buf payload.ip;
              buf_string buf payload.md5ofpass;
              buf_int8 buf ( match payload.is_slsk_supporter with
                               true -> 1
                             | false -> 0 )
          | Failure reason -> 
              (* TODO not sure why the below assert here:
              assert false; (* NOT SURE OF THIS PACKET *)
              ... but I instead write this buf_int8 line:
              *)
              buf_int8 buf 0;
              buf_string buf reason

      end
    
    module RoomList = struct
        (* note: server sends a filtered (more than 5 users) list after login,
           and not filtered if explicitly requested, it seems *)
        type room_info = {
            room_name   : string;
            room_nusers : int;
          }

        type t = {
            rooms : room_info list;
            rooms_private_owned : room_info list; (* owned by me *)
            rooms_private : room_info list;       (* except owned by me *)
            rooms_private_operated : string list;
        }

        let parse s =
          let rooms_names, pos = get_list get_string s 0 in
          let rooms_nusers, pos = get_list get_int_pos s pos in

          let rooms_private_owned_names, pos = get_list get_string s pos in
          let rooms_private_owned_nusers, pos = get_list get_int_pos s pos in

          let rooms_private_names, pos = get_list get_string s pos in
          let rooms_private_nusers, pos = get_list get_int_pos s pos in

          let rooms_private_operated, _ = get_list get_string s pos in

          let make_room_info_list names_list nusers_list =
            List.map2 ( fun name nusers ->
              { room_name = name; room_nusers = nusers; }
            ) names_list nusers_list
          in

          let rooms_private_operated_names, _ = get_list get_string s pos in
          {
            rooms                  =
              make_room_info_list rooms_names rooms_nusers;
            rooms_private_owned    =
              make_room_info_list
                rooms_private_owned_names
                rooms_private_owned_nusers;
            rooms_private          =
              (* except owned *)
              make_room_info_list
                rooms_private_names
                rooms_private_nusers;
            rooms_private_operated = rooms_private_operated;
          }

        let print t =
          lprintf "S2C.RoomList: rooms=%d, rooms_private_owned=%d, rooms_private_not_owned=%d, rooms_private_operated=%d\n"
                  (List.length t.rooms)
                  (List.length t.rooms_private_owned)
                  (List.length t.rooms_private)
                  (List.length t.rooms_private_operated)

        let write buf t =
          buf_list (fun buf {room_name=name; _} ->
            buf_string buf name
          ) buf t.rooms;
          buf_list (fun buf {room_name=_; room_nusers=nusers} ->
            buf_int buf nusers
          ) buf t.rooms;

          buf_list (fun buf {room_name=name; _} ->
            buf_string buf name
          ) buf t.rooms_private_owned;
          buf_list (fun buf {room_name=_; room_nusers=nusers} ->
            buf_int buf nusers
          ) buf t.rooms_private_owned;

          buf_list (fun buf {room_name=name; _}  ->
            buf_string buf name
          ) buf t.rooms_private;
          buf_list (fun buf {room_name=_; room_nusers=nusers} ->
            buf_int buf nusers
          ) buf t.rooms_private;

          buf_list buf_string buf t.rooms_private_operated

      end

    module WishlistInterval = struct
        type t = { interval : int }
        
        let parse s =
          let interval = get_int s 0 in
          { interval = interval }
        
        let print t =
          lprintf "S2C.WhishlistInterval: server=%d\n" t.interval
        
        let write buf t =
          buf_int buf t.interval
      
      end
   
    module PrivilegedUsers = struct
        type username = string

        type t = { priv_usernames: username list }
        
        let parse s =
          let priv_usernames,pos = get_list get_string s 0 in
          {
            priv_usernames = priv_usernames;
          }
        
        let print t =
          lprintf "S2C.PrivilegedUsers: priv_usernames=%d\n"
                   (List.length t.priv_usernames)
        (*; List.iter (fun u -> lprintf "  %s\n" u) t.priv_usernames*)
        
        let write buf t =
          buf_list buf_string buf t.priv_usernames
      
      end

    module UserStatus = struct
        type user_status =
        | Offline
        | Away
        | Online

        type t = {
          username : string;
          status   : user_status;
          privileged : bool; (* false <-> 0 <-> no privileged *)
        }

        let parse s =
          let username,pos = get_string s 0 in
          let status = (match (get_int s pos) with
                          0 -> Offline
                        | 1 -> Away
                        | 2 -> Online)
          in
          let privileged = if (get_uint8 s (pos+4)) = 0 then false else true in
          {
            username   = username;
            status     = status;
            privileged = privileged;
          }

        let print t =
          lprintf "S2C.UserStatus: username=%s, status=%s, privileged=%s\n"
                  t.username
                  ( match t.status with
                      Offline -> "Offline (aka 0)"
                    | Away -> "Away (aka 1)"
                    | Online -> "Online (aka 2)" )
                  ( match t.privileged with
                      false -> "false"
                    | true -> "true" )

        let write buf t =
          buf_string buf t.username;
          buf_int buf (match t.status with
                         Offline -> 0
                       | Away -> 1
                       | Online -> 2);
          buf_int8 buf (match t.privileged with false -> 0| true -> 1)
      end

    module Ping = struct
      type t = unit

      let parse s = ()

      let print t = lprintf "S2C.Ping.\n"

      end

    module GetUserStats = struct
      type t = {
          username : string;
          avg_speed : int;
          uploadnum : int;  (* \_ aioslsk implementation takes these two int32 *)
          unknown   : int;  (* /  as a single "uploads" int64 field instead    *)
          files     : int;
          dirs      : int;
      }

      let parse s =
        let username, pos = get_string s 0 in
        let avg_speed     = get_int s pos in
        let uploadnum     = get_int s (pos+4) in
        let unknown       = get_int s (pos+8) in
        let files_count   = get_int s (pos+12) in
        let dirs_count    = get_int s (pos+16) in
        {
          username  = username;
          avg_speed = uploadnum;
          uploadnum = uploadnum;
          unknown   = unknown;
          files     = files_count;
          dirs      = dirs_count;
        }

      let print t = lprintf "S2C.GetUserStats: username=%s, avg_speed=%d, uploadnum=%d, unknown=%d, files=%d, dirs=%d\n"
                            t.username t.avg_speed t.uploadnum t.unknown t.files t.dirs

      end

    module MessageUser = struct
      type t = {
        id        : int;
        timestamp : int;
        username  : string;
        message   : string;
        is_new    : bool;
      }

      let parse s =
          let id            = get_int s 0 in
          let timestamp     = get_int s 4 in
          let username, pos = get_string s 8 in
          let message, pos  = get_string s pos in
          let is_new        = match get_uint8 s pos with 0 -> false | _ -> true in
          { id        = id;
            timestamp = timestamp;
            username  = username;
            message   = message;
            is_new    = is_new;
          }

      let print t = lprintf "S2C.MessageUser: username=\"%s\", message=\"%s\", is_new=%b, id=%d, timestamp=%d (%s)\n"
                    t.username
                    t.message
                    t.is_new
                    t.id
                    t.timestamp
                    (time_diff_to_str
                     (float_of_int t.timestamp)
                     (BasicSocket.current_time ())
                    )
    end

    module ConnectToPeer = struct
        type t = {
            name : string;
            conn_type : string; (* 'P' *)
            ip : Ip.t;
            port : int;
            token : int;
            privileged : bool;
            (* TODO optional:
            has_obfuscated_port : int;
            obfuscated_port : int;
            *)
          }
        
        let parse s =
          let name,pos = get_string s 0 in
          let conn_type, pos = get_string s pos in
          let ip = get_ip s pos in
          let port = get_int s (pos+4) in
          let token = get_int s (pos+8) in
          let privileged = if (get_uint8 s (pos+12)) = 0 then false else true in
          {
            name = name;
            conn_type = conn_type;
            ip  = ip;
            port = port;
            token = token;
            privileged = privileged;
          }
        
        let print t =
          lprintf "S2C.ConnectToPeer: conn_type=%s, name=%s, ip=%s, port=%d, token=%d, privileged=%s\n"
            t.conn_type
            t.name
            (Ip.to_string t.ip)
            t.port
            t.token
            (string_of_bool t.privileged)
      
      end

    module CantConnectToPeer = struct
        (* S2C, server indicates to us that a peer failed to directly
           connect to us while trying to fulfill our request to do so *)
        type t = {
                token : int;
                user  : string option;
        }
        let parse s =
          let msg_len = String.length s in
          let token = get_int s 0 in
          let user, _ =
            if msg_len > 4
            then let u,pos = (get_string s 4) in
                 Some u,pos
            else None,4
          in
          { 
            token = token;
            user = user;
          }
        let print t =
          lprintf "S2C.CantConnectToPeer: %stoken=%d\n"
            (match t.user with
               None -> ""
             | Some user -> Printf.sprintf "user=\"%s\", " user )
            t.token
            
    end
    
    module JoinRoomReply = struct
        
        type user = {
            name : string;
            stats : user_status;
          }
        
        type t = {
            room : string;
            users : user list;
          }
        
        let parse s =
          let room,pos = get_string s 0 in
          let users, pos = get_list get_string s pos in
          let statuses, pos = get_list get_int_pos s pos in
          let stats, pos = get_list get_partial_user_status s pos in
          let slots, pos = get_list get_int_pos s pos in
          List.iter2 (fun u s -> u.status <- s) stats statuses;
          List.iter2 (fun u s -> u.slotsfull <- s) stats slots;
          { room = room; 
            users = List.map2 (fun name stats -> { name = name; stats = stats})
            users stats; }
        
        let print t =
          lprintf "S2C.JoinRoom: room=%s\n" t.room; 
          List.iter (fun u ->
              lprintf "   %s\n" u.name) t.users;
          lprint_newline ()
        
        let write buf t =
          lprintf  "******* JoinRoomReply not implemented *****\n"; 
          exit 70
      
      end
    
     module FileSearch = struct
        type t = {
            (* only filled when recv from server, not when sent to server *)
            username : string;
            id : int;
            words : string;
          }
        
        let parse s =  
          let username, pos = get_string s 0 in
          let id = get_int s pos in
          let s, pos = get_string s (pos+4) in
          { username = username; id = id; words = s; }
        
        let print t =
          lprintf "S2C.FileSearch: username=%s, id=%d, words=%s\n" t.username t.id t.words
          
      end

     (* we do not support yet distributed network messages
        but at least we should recognize some, e.g. this one
        sent to us after login
      *)
     module ParentMinSpeed = struct
         type t = { speed : int }

         let parse s =
           let speed = get_int s 0 in
           { speed = speed; }

         let print t = 
           lprintf "S2C.ParentMinSpeed: speed=%d\n" t.speed

         let write buf t = 
           buf_int buf t.speed

      end

     module ParentSpeedRatio = struct
         type t = { ratio : int }

         let parse s =
           let ratio = get_int s 0 in
           { ratio = ratio; }

         let print t = 
           lprintf "S2C.ParentSpeedRatio: ratio=%d\n" t.ratio

         let write buf t = 
           buf_int buf t.ratio

      end


    module CheckPrivileges = struct
      type t = { seconds_left : int }

      let parse s =
        let seconds_left = get_int s 0 in
        { seconds_left = seconds_left }

      let print t = lprintf "S2C.CheckPrivileges: seconds_left=%d\n" t.seconds_left

    end


    module ExcludedSearchPhrases = struct
      (* exact, case insensitive, match expected *)
      type t = { phrases : string list }

      let parse s =
        let phrases, _ = get_list get_string s 0 in
        {
          phrases = phrases;
        }

      let print t = lprintf "S2C.ExcludedSearchPhrases: phrases=%s"
          (List.fold_left
           (fun accum phrase -> accum ^ " " ^ phrase ^ "\n" ) "\n" t.phrases
          )

    end


    (* S2C type: *) 
    type t =
    | LoginAckReq of LoginAck.t
    | RoomListReq of RoomList.t
    | PrivilegedUsersReq of PrivilegedUsers.t
    | ConnectToPeerReq of ConnectToPeer.t
    | CantConnectToPeerReq of CantConnectToPeer.t
    | FileSearchReq of FileSearch.t
    | GetPeerAddressReplyReq of 
(* nick *) string * 
(* ip *)   Ip.t * 
(* port *) int
    | AddUserReplyReq of 
(* nick *)    string * 
(* present *) bool
    | UserStatusReq of UserStatus.t
    | PingReq of Ping.t
    | MessageUserReq of MessageUser.t 
    | GetUserStatsReq of GetUserStats.t
    | JoinRoomReplyReq of JoinRoomReply.t
    | UserJoinedRoomReq of 
(* room *)  string *
(* user *)  string *
(* status *) user_status
    | UserLeftRoomReq of 
(* room *)  string *
(* user *)  string
    | SayChatroomReq of
(* room *)    string *
(* user *)    string *
(* message *) string
    | ParentMinSpeedReq   of ParentMinSpeed.t
    | ParentSpeedRatioReq of ParentSpeedRatio.t
    | CheckPrivilegesReq of CheckPrivileges.t 
    | WishlistIntervalReq of WishlistInterval.t
    | ExcludedSearchPhrasesReq of ExcludedSearchPhrases.t
    | UnknownReq of int * string

(*
        servercodes = {Login:1,SetWaitPort:2,
                   GetPeerAddress:3,AddUser:5,GetUserStatus:7,SayChatroom:13,
                   JoinRoom:14,LeaveRoom:15,UserJoinedRoom:16,UserLeftRoom:17,
                   ConnectToPeer:18,MessageUser:22,MessageAcked:23,
                   FileSearch:26,GetUserStats:36,QueuedDownloads:40,
                   PlaceInLineResponse:60,RoomAdded:62,RoomRemoved:63,
                   RoomList:64,ExactFileSearch:65,AdminMessage:66, 
                   GlobalUserList:67,TunneledMessage:68,PrivilegedUsers:69,
CantConnectToPeer:1001}

                   Msg83:83,Msg84:84,Msg85:85,ParentInactivityTimeout:86,
                   SearchInactivityTimeout:87,MinParentsInCache:88,
                   Msg89:89,DistribAliveInterval:90,
                   AddToPrivileged:91,CheckPrivileges:92,CantConnectToPeer:1001,
                   HaveNoParent:71,SearchRequest:93,NetInfo:102,
                   WishlistSearch:103,WishlistInterval:104,
                   RoomTickerState:113,RoomTickerAdd:114,
                   RoomTickerRemove:115,RoomTickerSet:116}


Unknown: opcode 36
ascii: [
  (13)(0)(0)(0) q u a k e r o a t m e a l
  (0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)
(0)(0)(0)(0)(0)(1)(0)(0)(0)
  ]

*)
    (* S2C parser *)
    let parse if_next_msg_len_given_by_parser_ref opcode s =
      if_next_msg_len_given_by_parser_ref := None;
      try
        match opcode with
        | 1 (*SERVERCODE*)  -> LoginAckReq (LoginAck.parse s)
        | 3 (*SERVERCODE*)  -> 
            let name, pos = get_string s 0 in
            let ip = get_ip s pos in
            let port = get_int s (pos+4) in
            GetPeerAddressReplyReq (name, ip, port)
        | 5 (*SERVERCODE*)  -> 
            let s, pos = get_string s 0 in
            let present = get_uint8 s pos in
            AddUserReplyReq (s, present = 1)
        | 7 (*SERVERCODE*)  -> UserStatusReq (UserStatus.parse s)
        | 13 (*SERVERCODE*)  -> 
            let room_name, pos = get_string s 0 in
            let user_name, pos = get_string s pos in
            let message, pos = get_string s pos in
            SayChatroomReq (room_name, user_name, message)
        
        | 14 (*SERVERCODE*)  -> JoinRoomReplyReq (JoinRoomReply.parse s)
        | 16 (*SERVERCODE*)  ->
            let room, pos = get_string s 0 in
            let user, pos = get_string s pos in
            let status, pos = get_user_status s pos in            
            UserJoinedRoomReq (room, user, status)
        | 17 (*SERVERCODE*)  -> 
            let room, pos = get_string s 0 in
            let user, pos = get_string s pos in
            UserLeftRoomReq (room, user)
            
        | 18 (*SERVERCODE*)  -> ConnectToPeerReq (ConnectToPeer.parse s)
        | 22 (*SERVERCODE*)  -> MessageUserReq (MessageUser.parse s) 
(*      | 22 (*SERVERCODE*)  -> (* Message User *)
            
            int: message ID
            int: timestamp
              string: username
            string: message
*)
            
(*        | 23 (*SERVERCODE*)  ->
(* MessageAcked : otherwise, the server keeps sending *)
            int : message ID
*)

        | 26 -> FileSearchReq (FileSearch.parse s)
            
        | 32 -> PingReq (Ping.parse s)
        | 36 -> GetUserStatsReq (GetUserStats.parse s)
            
(*        | 40 (*SERVERCODE*) ->
 Queued Downloads 
            string : username
              int : slotsfull
*)
            
(*        | 60 (*SERVERCODE*) ->
 PlaceInLineResponse 
            string: username
              int : token
            int : place
*)
            
(*        | 62 (*SERVERCODE*) ->
 RoomAdded 
string : room name
  *)
            
(*        | 63 (*SERVERCODE*) ->
 RoomRemoved 
            string : room name
*)            

        | 64 (*SERVERCODE*) -> RoomListReq (RoomList.parse s)
(*        | 65 (*SERVERCODE*) ->
 ExactFileSearch 
            int : token
              string : filename
              string : folder
              int : size
              int : checksum
            string : username
*)
            
(*        | 66 (*SERVERCODE*) ->
  AdminMessage 
            string : message
*)
  
(*        | 67 (*SERVERCODE*) ->
 GlobalUserList : comme JoinRoom 
*)
        | 69 (*SERVERCODE*) -> PrivilegedUsersReq (PrivilegedUsers.parse s)
        | 83 -> ParentMinSpeedReq (ParentMinSpeed.parse s)
        | 84 -> ParentSpeedRatioReq (ParentSpeedRatio.parse s)
        | 92 -> CheckPrivilegesReq (CheckPrivileges.parse s) 
        | 104 -> WishlistIntervalReq (WishlistInterval.parse s)
        | 160 -> ExcludedSearchPhrasesReq (ExcludedSearchPhrases.parse s)
        | 1001 -> CantConnectToPeerReq (CantConnectToPeer.parse s)
        | _ -> raise Not_found
      with
        e -> 
          lprintf "From server (exception %s):\n" (Printexc2.to_string e); 
          unknown unknown_prefix opcode s;
          UnknownReq (opcode, s)
    
    let print t =
      match t with
        LoginAckReq t -> LoginAck.print t  
      | MessageUserReq t -> MessageUser.print t
      | ConnectToPeerReq t -> ConnectToPeer.print t
      | CantConnectToPeerReq t -> CantConnectToPeer.print t
      | RoomListReq t -> RoomList.print t
      | PrivilegedUsersReq t -> PrivilegedUsers.print t
      | GetPeerAddressReplyReq (name, ip, port) ->
          lprintf "S2C.GetPeerAddressReply: username=%s, ip=%s, port=%d\n"
                  name (Ip.to_string ip) port
      | AddUserReplyReq (name, present) ->
          lprintf "S2C.AddUserReply: name=%s, present=%s\n"
                   name (string_of_bool present);
      | UserStatusReq t -> UserStatus.print t
      | PingReq t -> Ping.print t
      | GetUserStatsReq t -> GetUserStats.print t
      | UserJoinedRoomReq (room, user, _) -> 
          lprintf "S2C.UserJoinRoom: room=%s, user=%s\n" room user; 
      | UserLeftRoomReq (room, user) ->
          lprintf "S2C.UserLeftRoom: room=%s, user=%s\n" room user
      | JoinRoomReplyReq t -> JoinRoomReply.print t
      | SayChatroomReq (room, user, message) ->
          lprintf "S2C.SayChatRoom: room=%s, user=%s, message=%s\n"
                   room user message;
      | FileSearchReq t -> FileSearch.print t
      | ParentMinSpeedReq  t -> ParentMinSpeed.print t
      | ParentSpeedRatioReq  t -> ParentSpeedRatio.print t
      | CheckPrivilegesReq  t -> CheckPrivileges.print t
      | WishlistIntervalReq t -> WishlistInterval.print t
      | ExcludedSearchPhrasesReq t -> ExcludedSearchPhrases.print t
      | UnknownReq (opcode, s) -> unknown unknown_prefix opcode s
    
    let write buf t =
      match t with
        LoginAckReq t -> buf_int buf 1; LoginAck.write buf t  
      | RoomListReq t -> buf_int buf 64; RoomList.write buf t
    (*| WishlistIntervalReq t -> buf_int buf 104; WishlistInterval.write t *)
      | PrivilegedUsersReq t -> buf_int buf 69; PrivilegedUsers.write buf t
      | GetPeerAddressReplyReq (name, ip, port) ->
          buf_int buf 3;
          buf_string buf name;
          buf_ip buf ip;
          buf_int buf port
      | AddUserReplyReq (name, present) ->
          buf_int buf 5;
          buf_string buf name;
          buf_int8 buf (if present then 1 else 0)
      | UserJoinedRoomReq (room, user, status) -> 
          buf_int buf 16;
          buf_string buf room;
          buf_string buf user;
          buf_user_status buf status
      | JoinRoomReplyReq t ->
          buf_int buf 14;
          JoinRoomReply.write buf t
      | UserLeftRoomReq (room, user) ->
          buf_int buf 17;
          buf_string buf room;
          buf_string buf user
    (*| UserStatusReq (user, status) ->
          buf_int buf 7;
          UserStatus.write t *)
          
      | SayChatroomReq (room, user, message) ->
          buf_int buf 13;
          buf_string buf room;
          buf_string buf user;
          buf_string buf message
      | ParentMinSpeedReq t -> buf_int buf 83; ParentMinSpeed.write buf t 

      | ParentSpeedRatioReq t -> buf_int buf 84; ParentSpeedRatio.write buf t

      | UnknownReq (opcode, s) -> 
          buf_int buf opcode;
          Buffer.add_string buf s

  end
  
  
module C2C = struct

    let unknown_prefix = "C2C"

    type file = {
        (* we use int internally but treat it as uint8 when net exchanged:
           get uint8, write uint8 *)
        file_code : int;
        file_name : string;
        file_size : int64;
        file_format : string;
        file_tags : (int * int) list;
      }
    
    let get_file s pos =
      let code = get_uint8 s pos in
      let name, pos = get_string s (pos+1) in
      let size64 = get_int64 s pos in
      let size64_32 = get_uint64_32 s pos in
      let size_checkbug = get_uint8 s (pos+7) in
      let format, pos = get_string s (pos+8) in
      let tags, pos = get_list (fun s pos ->
            (get_int s pos, get_int s (pos+4)), pos+8) s pos
      in
      {
        file_code = code;
        file_name = name;
        file_size =
          if   size_checkbug = 255
            (* I copy here Nicotine+ approach,
               see slskmessages.py class FileListMessage, def parse_file_size:
               Soulseek NS bug: >2 GiB files show up as ~16 EiB when unpacking
               the size as uint64 (8 bytes), due to the first 4 bytes containing
               the size, and the last 4 bytes containing garbage
               (a value of 4294967295 bytes, integer limit).
               Only unpack the first 4 bytes to work around this issue.       *)
          then size64_32
               (* Otherwise, everything looks fine, use parsed size as usual *)
          else size64;
        file_format = format;
        file_tags = tags;
      }, pos

    type filedata_attributes =
          | Bitrate     of int  (*kbps*)
          | Duration    of int  (*s*)
          | Vbr         of bool (*0 false or 1 true*)
          | Encoder     of int  (*unused*)
          | Sample_rate of int  (*Hz*)
          | Bit_depth   of int  (*bits*)

    (* e.g. see parse_file_attributes in Nicotine+ *)
    let fileattr_int_to_vari (k,v) =
          match k with
          | 0->Bitrate     v
          | 1->Duration    v
          | 2->Vbr         (if v = 0 then false else true)
          | 3->Encoder     v
          | 4->Sample_rate v
          | 5->Bit_depth   v

    let fileattr_vari_to_int k =
          match k with
          | Bitrate     v -> 0,v
          | Duration    v -> 1,v
          | Vbr         v -> 2,(if v = false then 0 else 1)
          | Encoder     v -> 3,v
          | Sample_rate v -> 4,v
          | Bit_depth   v -> 5,v

    let fileattr_to_str (k,v) =
          match (fileattr_int_to_vari (k,v)) with
          | Bitrate     v -> Printf.sprintf "Bitrate:%dkbps" v
          | Duration    v -> Printf.sprintf "Duration:%ds" v
          | Vbr         v -> Printf.sprintf "Duration:%s"
                                             (if v = false
                                              then "false/0" else "true/1")
          | Encoder     v -> Printf.sprintf "Encoder:%d" v
          | Sample_rate v -> Printf.sprintf "Sample_rate:%dHz" v
          | Bit_depth   v -> Printf.sprintf "Bit_depth:%dbits" v

    let filedata_to_str file =
        let file_attribs =
          List.map fileattr_to_str file.file_tags |> String.concat ", "
        in
        Printf.sprintf "code: %d; name: \"%s\"; size: %Ld; format: %s; tags: %s"
        file.file_code
          file.file_name file.file_size file.file_format file_attribs

    let buf_file buf file =
        buf_int8 buf file.file_code;
        buf_string buf file.file_name;
        (* I think we can write the full int64,
           so I use buf_int64 and not buf_int64_32 *)
        buf_int64 buf file.file_size;
        buf_string buf file.file_format;
        buf_list (fun buf (k,v) -> buf_int buf k; buf_int buf v) buf file.file_tags;

    type dir = {
      dir_name : string;
      files : file list;
    }

    let get_dir s pos =
      let dir_name, pos = get_string s pos in
      let files, pos = get_list get_file s pos in
      { dir_name  = dir_name;
        files     = files;
      }, pos

    let dirs_to_str dirs =
      List.map (fun dir ->
        let files_str =
          List.map filedata_to_str dir.files |> String.concat "\n  "
        in
        Printf.sprintf " Subdir name: \"%s\", num_files %d\n  %s"
                        dir.dir_name (List.length dir.files) files_str
      ) dirs |> String.concat "\n"

    let buf_dir buf dir =
      buf_string buf dir.dir_name;
      buf_list buf_file buf dir.files

    module PeerPierceFirewall = struct
        type t = {
           token : int;  
        }

        let parse s =
          let token = get_int s 0 in
          {
            token = token;
          }

        let print t =
          lprintf "C2C.PeerPierceFirewall: token=%d \n" t.token

        let write buf t =
          buf_int buf t.token
      end

    module PeerInit = struct
        type t = {
            name : string;
            conn_type : string;
            token : int;
        }

        let parse s =
          let name, pos = get_string s 0 in
          let conn_type, pos = get_string s pos in
          let token = get_int s pos in
          {
            name      = name;
            conn_type = conn_type;
            token     = token;
          }

        let is_conn_type_F s =
          (parse s).conn_type = "F"

        let print t =
          lprintf "C2C.PeerInit: name=\"%s\", conn_type=\"%s\", token=%d\n"
                   t.name t.conn_type t.token

        let write buf t =
          buf_string buf t.name;
          buf_string buf t.conn_type;
          buf_int buf t.token

      end

    module FileTransferInit = struct
        (* mandatorily sent right after PeerInit F
           (or PeerPierceFirewall related to ConnectToPeer F) *)
        type t = { token : int }

        let parse s =
          let token = get_int s 0 in
          { token = token; }

        let print t =
          lprintf "C2C.FileTransferInit: token=%d\n" t.token

        let write buf t =
          buf_int buf t.token
      end

    module FileOffset = struct
        (* mandatorily sent after receiving FileTransferInit *)
        type t = { offset : int64; }

        let parse s =
          let offset = get_int64 s 0 in
          { offset = offset; }

        let print t =
          lprintf "C2C.FileOffset: offset=%Ld bytes\n" t.offset

        let write buf t =
          buf_int64 buf t.offset
      end

    module UploadQueueNotification = struct
      type t = unit
      let parse s = ()
      let print t = lprintf "C2C.UploadQueueNotification.\n"
      let write buf t = ()
      end

    module TransferRequest = struct
        type direction = Upload | Download

        type t =
          { direction : direction;
            token     : int;
            filename  : string;
            filesize  : int64;
          }

        let parse s =
          let direction     = if 1 = (get_int s 0) then Upload else Download in
          let token         = get_int s 4 in
          let filename, pos = get_string s 8 in
          let filesize      =
              (* N.b: size is optional;
                 Nicotine+ uses that instead of  pos < String.lenght s *)
              if direction = Upload
              then get_int64 s pos
              else Int64.zero
          in
          { direction = direction;
            token     = token;
            filename  = filename;
            filesize  = filesize; 
          }

        let print t =
          lprintf "C2C.TransferRequest: direction=%s, token=%d, filename=\"%s\", size=%Ld\n"
          (if t.direction = Upload
           then Printf.sprintf "1(sender pushes)"
           else Printf.sprintf "0(non-1, deprecated receiver pulls)"
          )
          t.token t.filename t.filesize

        let write buf t =
          buf_int       buf (if t.direction = Upload then 1 else 0);
          buf_int       buf t.token;
          buf_string    buf t.filename;
          (* I think we can write the full int64,
             so I use buf_int64 and not buf_int64_32 *)
          buf_int64     buf t.filesize;
      end

    module TransferReply = struct
        type transfer_ok_reply   =
          { token : int;
            (* Optional *)
            size : int64 option;
          }
        type transfer_fail_reply =
          { token : int;
            (* Optional *)
            reason : tx_rejection_reason option;
          }
        type t =
          | TransferOkReplyReq of transfer_ok_reply
          | TransferFailReplyReq of transfer_fail_reply

        let parse s =
          let data_len = String.length s in
          let token = get_int s 0 in
          let allowed = match (int_of_char s.[4]) with 1 -> true | _ -> false in
          if allowed then
            let size =
              if data_len = 5
              then None
              else Some (get_int64 s 5)
            in
            TransferOkReplyReq { token = token; 
              size = size;
          }
          else
            let reason, _ =        
              if data_len = 5
              then None, 0
              else let reason_str, pos = get_string s 5 in
                   Some (tx_rej_reason_to_type reason_str), pos
            in 
            TransferFailReplyReq { token = token;
              reason = reason;
          }
 
        let print t =
          match t with
          | TransferOkReplyReq   t ->
            lprintf "C2C.TransferReplyOk: token=%d%s\n"
            t.token (match t.size with
                     | None -> "\n"
                     | Some size -> Printf.sprintf ", filesize=%Ld\n" size
            )
          | TransferFailReplyReq t ->
            lprintf "C2C.TransferReplyFail: token=%d%s"
            t.token (match t.reason with
                     | None -> "\n"
                     | Some reason -> Printf.sprintf ", reason=%s\n"
                                       (tx_rej_reason_to_str reason)
            )

        let write buf t =
          match t with
          | TransferOkReplyReq   t ->
            buf_int buf t.token;
            buf_int8 buf 1;
            (match t.size with Some size -> buf_int64 buf size | _ -> ())
          | TransferFailReplyReq t ->
            buf_int buf t.token;
            buf_int8 buf 0;
            (match t.reason with
               Some reason -> buf_string buf (tx_rej_reason_to_str reason)
             | _ -> ())
            
      end

    module TransferQueue = struct
        (* aka QueueUpload *)
        type t = { filename : string }

        let parse s =
          let filename, _ = get_string s 0 in
          { filename = filename }

        let print t =
          lprintf "C2C.TransferQueue: filename=\"%s\"\n" t.filename

        let write buf t =
          buf_string buf t.filename
      end
    
    module TransferQueueFailed = struct
        (* Aka UploadDenied,
           sent to reject TransferQueue (aka QueueUpload) attempts
           and previously queued files.
           Note: do not confuse with UploadFailed, see later.
        *)
        type t = 
          { filename : string;
            reason   : tx_rejection_reason;
          }

        let parse s =
          let filename, pos = get_string s 0 in
          let reason_str, _ = get_string s pos in
          { filename = filename;
            reason   = tx_rej_reason_to_type reason_str;
          } 

        let print t =
          lprintf "C2C.TransferQueueFailed: filename=\"%s\", reason=%s\n"
          t.filename (tx_rej_reason_to_str t.reason)

        let write buf t =
          buf_string buf t.filename;
          buf_string buf (tx_rej_reason_to_str t.reason)

      end

    module PlaceInQueueRequest = struct
        type t = { filename : string }

        let parse s =
          let filename,_ = get_string s 0 in
          { filename = filename } 

        let print t =
          lprintf "C2C.PlaceInQueueRequest: filename=\"%s\"\n" t.filename

        let write buf t =
          buf_string buf t.filename

      end

    module PlaceInQueueReply = struct
        type t =
          { filename : string;
            place    : int;
          }

        let parse s =
          let filename, pos = get_string s 0   in
          let place         = get_int    s pos in
          { filename = filename;
            place    = place;
          }

        let print t =
          lprintf "C2C.PlaceInQueueReply: filename=\"%s\", place=%d\n"
          t.filename t.place

        let write buf t =
          buf_string buf t.filename;
          buf_int    buf t.place
      end

    module UploadFailed = struct
        (* Sent whenever a file connection of an active upload closes.
           The recipient either
           - re-queues the upload (download on their end
             so peer's ask_for_files equiv),
           - or ignores the message if transfer finished.
           Do not confuse with TransferQueueFailed (aka UploadDenied),
           related to upload negotiating phase.
           Note: Soulseek NS clients can also send
                 this message when a file cannot be read. 
        *)
        type t = { filename : string }

        let parse s =
          let filename,_ = get_string s 0 in
          { filename = filename } 

        let print t =
          lprintf "C2C.UploadFailed: filename=\"%s\"\n" t.filename

        let write buf t =
          buf_string buf t.filename

      end

    module SharedFileList = struct
        
        type t = {
           dirs : dir list;
           unknown : int;
           locked_dirs : dir list;
        }
        
        let parse s =
          let s = Zlib2.uncompress_string s in
          let data_len = String.length s in
          let dirs, pos = get_list get_dir s 0 in
          let unknown = get_int s pos in
          let locked_dirs, _ =
            if pos+4 = data_len
            then [], pos+4
            else get_list get_dir s (pos+4)
          in
          { dirs = dirs;
            unknown = unknown; (*should be 0*)
            locked_dirs = locked_dirs;
          }

        let print t = lprintf "C2C.SharedFileList:\n%s\n%s"
          (dirs_to_str t.dirs)
          (if (List.length t.locked_dirs) = 0
           then "" else " (locked:)\n" ^ (dirs_to_str t.locked_dirs) ^ "\n")

        let write buf t =
          let lbuf = Buffer.create 80 in
          buf_list buf_dir lbuf t.dirs;
          buf_int lbuf 0; (* t.unknown *)
          if (List.length t.locked_dirs) <> 0
          then buf_list buf_dir lbuf t.locked_dirs;
          let s = Bytes.to_string (Buffer.to_bytes lbuf) in
          (* We need to avoid inserting number of bytes,
             hence we call add_string directly, not via buf_string.
             Note: if level:0 it will not compress but add zip hdrs I beleave,
             could help debugging *)
          Buffer.add_string buf (Zlib2.compress_string ~level:6 s)

      end

    module FolderContentsRequest = struct
        type t = { token : int;
                   dir : string
        }

        let parse s =
          let token = get_int s 0 in
          let dir,_ = get_string s 4 in
          { token = token;
            dir = dir;
          } 

        let print t =
          lprintf "C2C.FolderContentsRequest: token=%d, dir=%s\n" t.token t.dir

        let write buf t =
          buf_int buf t.token;
          buf_string buf t.dir
      end

    module FolderContentsResponse = struct

        type t = {
          token : int;
          dir_name : string;
          subdirs : dir list;
        }

        let parse s =
          let s = Zlib2.uncompress_string s in
          let token = get_int s 0 in

          let dir_name,pos = get_string s 4 in
          let subdirs, pos = get_list get_dir s pos in

          { token       = token;
            dir_name    = dir_name;
            subdirs     = subdirs;
          }

        let print t =
          let subdirs_str = dirs_to_str t.subdirs in
          lprintf "C2C.FolderContentsReply: token=%d, dir=\"%s\", num_subdirs=%d\n%s\n"
          t.token t.dir_name (List.length t.subdirs) subdirs_str

        let write buf t =
          let lbuf = Buffer.create 80 in
          buf_int lbuf t.token;
          buf_string lbuf t.dir_name;
          buf_list buf_dir lbuf t.subdirs;
          let s = Bytes.to_string (Buffer.to_bytes lbuf) in
          (* Add string directly, with no lenght int in front *)
          Buffer.add_string buf (Zlib2.compress_string ~level:6 s)

      end
 
   
    module FileSearchResult = struct
        (* aka PeerSearchReply *)
        type t = {
            user : string;
            id : int;
            results : file list;
            has_slots_free: bool; (* 0 false, 1 true *)
            avg_speed : int; (* ul *)
            queue_size : int;
            unknown : int;
            locked_results : file list;
          }
        
        let parse s = 
          let s = Zlib2.uncompress_string s in
          let data_len = String.length s in
          let user, pos = get_string s 0 in
          let id = get_int s pos in
          let results, pos = get_list get_file s (pos+4) in
          let has_slots_free = if (get_uint8 s pos) = 0 then false else true in
          let avg_speed = get_int s (pos+1) in
          let queue_size = get_int s (pos+5) in 
          let unknown = get_int s (pos+9) in (*should be always 0 *)
          (* If no locked results, the message could just omit this info,
             case of Nicotine+ *)
          let locked_results, _ =
            if pos+13 = data_len
            then [], pos+13
            else get_list get_file s (pos+13)
          in
          {
            user = user;
            id = id;
            results = results;
            has_slots_free = has_slots_free;
            avg_speed = avg_speed;
            queue_size = queue_size;
            unknown = unknown;
            locked_results = locked_results;
          }


        (* TODO: Add those results to the list if id = id
           of the FileSearch we sent --zcat *)

        let print t = 
            let results_str =
              List.map
                filedata_to_str t.results |> String.concat "\n         "
            in
            let locked_results_str =
              List.map
                filedata_to_str
                t.locked_results |> String.concat "\n                 "
            in
            lprintf "C2C.FileSearchResult: user=\"%s\", id=%d, has_free_slots=%d, avg_speed=%d, queue_size=%d\n files = %s\n locked_results = %s\n"
                     t.user t.id (if t.has_slots_free then 1 else 0)
                     t.avg_speed t.queue_size results_str locked_results_str

        let write buf t =
            let lbuf = Buffer.create 80 in
            buf_string lbuf t.user;
            buf_int lbuf t.id;
            buf_list buf_file lbuf t.results;
            buf_int8 lbuf (if t.has_slots_free then 1 else 0);
            buf_int lbuf t.avg_speed;
            buf_int lbuf t.queue_size;
            buf_int lbuf t.unknown;
            if (List.length t.locked_results) <> 0
            then buf_list buf_file lbuf t.locked_results;
            let s = Bytes.to_string (Buffer.to_bytes lbuf) in
            Buffer.add_string buf (Zlib2.compress_string s)
      end

    module UserInfoRequest = struct
      type t = unit
      let parse s = ()
      let print t = lprintf "C2C.UserInfoRequest.\n"
      let write buf t = ()
      end

    module UserInfoResponse = struct
      type upload_permitted_status =
             NoOne (*0*)
           | EveryOne (*1*)
           | ListedUsersOnly (*2*)
           | PermittedUsersOnly (*3*)
      type t = {
        description : string;
        has_pic : bool;
        pic : bytes option;
        total_upl : int;
        queue_size : int;
        has_slots_free : bool;
        upload_permitted : upload_permitted_status option;
      }

      let parse s =
        let data_len = String.length s in
        let description,pos = get_string s 0 in
        let has_pic,pos = if (get_uint8 s pos) = 0 then false,pos+1 else true,pos+1 in
        let pic,pos =
              if has_pic && (get_int s pos) > 0
              then Some
                     (Bytes.sub (Bytes.of_string s) (pos+4) (get_int s pos)),
                     pos+4+(get_int s pos)
              else None,pos
        in
        let total_upl = get_int s pos in
        let queue_size = get_int s (pos+4) in
        let has_slots_free = if (get_uint8 s (pos+8)) = 0 then false else true
        in
        let upload_permitted =
          if data_len = (pos+9)
          then None
          else (
            match (get_int s (pos+9)) with
            | 0 -> Some NoOne
            | 1 -> Some EveryOne
            | 2 -> Some ListedUsersOnly
            | 3 -> Some PermittedUsersOnly
            | _ -> None
          )
        in
        { description = description;
          has_pic = has_pic;
          pic = pic;
          total_upl = total_upl;
          queue_size = queue_size;
          has_slots_free = has_slots_free;
          upload_permitted = upload_permitted;
        }

      let print t =
        lprintf "C2C.UserInfoResponse:\n description=\"%s\", has_pic=%b, total_upl=%d, queue_size=%d, has_slots_free=%b, upload_permitted=%s\n"
                t.description
                (if t.has_pic && (match t.pic with
                                  | Some _ -> true
                                  | _      ->false)
                 then true else false
                )
                t.total_upl
                t.queue_size
                t.has_slots_free
                (match t.upload_permitted with
                | None -> "<unspecified>"
                | Some NoOne -> "NoOne"
                | Some EveryOne -> "Everyone"
                | Some ListedUsersOnly -> "ListedUsersOnly" 
                | Some PermittedUsersOnly -> "PermittedUsersOnly"
                )

      let write buf t =
        buf_string buf t.description;
        buf_int8 buf (if t.has_pic then 1 else 0);
        (match t.pic with
         | None -> if t.has_pic then buf_int buf 0 else ()
         | Some pic ->
           buf_int buf (Bytes.length pic);
           Buffer.add_bytes buf pic
        );
        buf_int buf t.total_upl;
        buf_int buf t.queue_size;
        buf_int8 buf (if t.has_slots_free then 1 else 0);
        (match t.upload_permitted with
         | None -> ()
         | _ ->
           buf_int buf
            (match t.upload_permitted with
             | Some NoOne -> 0
             | Some EveryOne -> 1
             | Some ListedUsersOnly -> 2
             | Some PermittedUsersOnly -> 3)
        )
      end
 
   
    (* C2C main type: *)
    type t = 
    | PeerPierceFirewallReq of PeerPierceFirewall.t
    | PeerInitReq of PeerInit.t
    | FileTransferInitReq of FileTransferInit.t
    | FileOffsetReq of FileOffset.t
    | TransferQueueReq of TransferQueue.t
    | UploadQueueNotificationReq of UploadQueueNotification.t
    | TransferRequestReq of TransferRequest.t
    | TransferReplyReq of TransferReply.t
    | GetSharedFileListReq
    | SharedFileListReq of SharedFileList.t
    | FileSearchResultReq of FileSearchResult.t
    | UserInfoRequestReq of (UserInfoRequest.t)
    | UserInfoResponseReq of (UserInfoResponse.t)
    | FolderContentsRequestReq of FolderContentsRequest.t
    | FolderContentsResponseReq of FolderContentsResponse.t
    | TransferQueueFailedReq of TransferQueueFailed.t
    | PlaceInQueueRequestReq of PlaceInQueueRequest.t
    | PlaceInQueueReplyReq   of PlaceInQueueReply.t
    | UploadFailedReq        of UploadFailed.t
    | FileSearchRequestReq of 
(* request id *) int *
(* search term *) string
      
    | UnknownReq of int * string
      (*
    peercodes = {GetSharedFileList:4, SharedFileList:5, FileSearchRequest:8,
                FileSearchResult:9,
                UserInfoRequest:15,UserInfoReply:16, FolderContentsRequest:36,
                FolderContentsResponse:37, TransferRequest:40,
                TransferResponse:41,PlaceholdUpload:42,QueueUpload:43,
                PlaceInQueue:44,UploadFailed:46,QueueFailed:50,PlaceInQueueRequest:51}
*)
      
    (* C2C parser: *)
    let parse file_tx_mode_ref if_next_msg_len_given_by_parser_ref opcode s =
     (* Reset it at first, maybe later is set differently *)
     if_next_msg_len_given_by_parser_ref := None;
     if !file_tx_mode_ref
     then begin
       (* !file_tx_mode_ref equals true signals that we need the
          mode to parse a _piggybacked_ FileTransferInitReq
          (that has no opcode) so parsing a PeerInit for F conn - see later -
          will enable file_tx_mode_ref in params list,
          and this block parses the subsequent FileTransferInit msg
          plus disable file_tx_mode_ref - anyway the handler of
          FileTransferInitReq will discard this soulseek_handler_generic
          and set a different function with TcpBufferedSocket.set_reader -.,
          see SlskClients.client_to_client *)
       file_tx_mode_ref := false;
       FileTransferInitReq {token = opcode;}
     end
     else begin
      try
        match opcode with          
        (*- -> FileTransferInitReq has associated no opcode
               since is meant to be used in F conns
               as single msg possible after init *)
        (*- -> FileOffsetReq has associated no opcode
               since is meant to be used in F conns
               and as single response possible (response to FileTransferInitReq)
               *)
        | 0 -> PeerPierceFirewallReq (PeerPierceFirewall.parse s)
        | 1 -> if PeerInit.is_conn_type_F s
          then begin
            (* Next, _piggybacked_, msg right after this one will be
               FileTransferInit; since it comes piggybacked
               the parser would need special behavior changes enabled
               now on the fly;
               (n.b: but if FileTransferInit comes via an indirect
               connection - e.g. PeerPierceFirewall above -,
               there is no piggybacking and the behaviour changes
               are not enabled on the fly but
               when TcpBufferedSocket.set_reader is set) *)
            (* 1. change the behaviour of this parse function *)
            file_tx_mode_ref := true;
            (* 2. also notify back to caller
                  - e.g. soulseek_handler_generic func -
                  that next msg comes without msg_len integer in front so
                  here we specify to caller that msg_len will be 4 bytes *)
            if_next_msg_len_given_by_parser_ref := Some 4
          end;
          PeerInitReq (PeerInit.parse s)
        | 4 -> GetSharedFileListReq
        | 5 -> SharedFileListReq (SharedFileList.parse s)
        | 8 -> 
            let search_id = get_int s 0 in
            let search_term, pos = get_string s 4 in
            FileSearchRequestReq (search_id, search_term)
        | 9 -> FileSearchResultReq (FileSearchResult.parse s)
        | 15 -> UserInfoRequestReq (UserInfoRequest.parse s)
        | 16 -> UserInfoResponseReq (UserInfoResponse.parse s)
(*      | 15 ->  UserInfoRequest *)
(*      | 16 ->  UserInfoReply 
            string : user description
              byte: has a picture ?
              string : present if pic = 1
                int : user uploads
                int : total downloads
                int : queue size
                int : slots avail
*)              
        | 36 -> FolderContentsRequestReq (FolderContentsRequest.parse s)
        | 37 -> FolderContentsResponseReq   (FolderContentsResponse.parse s)
        | 52 -> UploadQueueNotificationReq (UploadQueueNotification.parse s)
        | 40 -> TransferRequestReq (TransferRequest.parse s)
        | 41 -> TransferReplyReq (TransferReply.parse s)
(*        | 42 -> PlaceholdUpload 
            string : filename 
*)
        | 43 -> TransferQueueReq (TransferQueue.parse s)

(*        | 43 -> QueueUpload 
            string : filename
*)            

        | 44 -> PlaceInQueueReplyReq (PlaceInQueueReply.parse s)
(*        | 44 ->  PlaceInQueue 
            string : filename
              int : place
*)

        | 46 -> UploadFailedReq (UploadFailed.parse s)
(*         | 46 -> UploalFailed 
            string : filename
*)

        | 50 -> TransferQueueFailedReq (TransferQueueFailed.parse s)
(*        | 50 -> QueueFailed 
            string : filename
              string : reason
*)
        | 51 -> PlaceInQueueRequestReq (PlaceInQueueRequest.parse s)
(*        | 51 -> PlaceInQueueRequest *)            
            
        | _ -> raise Not_found
      with
        e -> 
          lprintf_nl "Exception while handling message from peer: %s"
                      (Printexc2.to_string e); 
          lprint_newline ();
          unknown unknown_prefix opcode s;
          UnknownReq (opcode, s)
     end
    
    let print t =
      match t with
      | PeerPierceFirewallReq t -> PeerPierceFirewall.print t
      | PeerInitReq t           -> PeerInit.print t
      | FileTransferInitReq t   -> FileTransferInit.print t
      | FileOffsetReq t         -> FileOffset.print t
      | GetSharedFileListReq -> 
          lprintf "C2C.GetSharedFileListReq\n"
      | FolderContentsRequestReq t -> FolderContentsRequest.print t
      | FolderContentsResponseReq t -> FolderContentsResponse.print t
(*
      | FolderContentsReplyReq folders ->
          lprintf "FolderContentsReplyReq"; lprint_newline ();
          List.iter (fun (s, dirs) ->
              lprintf "  Folder: %s" s; lprint_newline ();
              List.iter (fun (dir, files) ->
                  lprintf "    Directory: %s" dir; lprint_newline ();
                  (*
                  List.iter (fun file ->
                      lprintf "      %50s%Ld" 
                        file.file_name file.file_size; lprint_newline ();
                  ) files; *)
              ) dirs
          ) folders
*)
      | FileSearchRequestReq (search_id, search_term) ->
          lprintf "C2C.FileSearchRequestReq: search_id=%d, search_term=%s"
            search_id search_term
      | UserInfoRequestReq t -> (UserInfoRequest.print t)
      | UserInfoResponseReq t -> (UserInfoResponse.print t)
      | UploadQueueNotificationReq t ->
        UploadQueueNotification.print t
      | TransferRequestReq t ->
        TransferRequest.print t
      | TransferReplyReq t ->
        TransferReply.print t
      | TransferQueueReq t ->
        TransferQueue.print t

      | PlaceInQueueReplyReq t ->
        PlaceInQueueReply.print t

      | UploadFailedReq t ->
        UploadFailed.print t

      | TransferQueueFailedReq t ->
        TransferQueueFailed.print t

      | PlaceInQueueRequestReq t ->
        PlaceInQueueRequest.print t

      | FileSearchResultReq t -> FileSearchResult.print t
      | SharedFileListReq t -> SharedFileList.print t
      | UnknownReq (opcode, s) -> unknown unknown_prefix opcode s
          
    let write buf t =
      match t with
      (* note: init messages PeerPierceFirewall and PeerInit
         use only 1 byte for writing the operation code, not 4 bytes *)
      | PeerPierceFirewallReq t ->
        buf_int buf 0; buf_int8 buf 0; PeerPierceFirewall.write buf t
      | PeerInitReq t           ->
        buf_int buf 0; buf_int8 buf 1; PeerInit.write buf t
      | FileTransferInitReq t   ->
        FileTransferInit.write buf t
      | FileOffsetReq t         ->
        FileOffset.write buf t
      | GetSharedFileListReq -> buf_int buf 4
      | FolderContentsRequestReq  t ->
        buf_int buf 36; FolderContentsRequest.write buf t
          (*buf_int buf 1; buf_string buf dir*)
      | FolderContentsResponseReq t ->
        buf_int buf 37; FolderContentsResponse.write buf t
      | UploadQueueNotificationReq t ->
        buf_int buf 52;
        UploadQueueNotification.write buf t
      | TransferRequestReq t ->
        buf_int buf 40;
        TransferRequest.write buf t
      | TransferReplyReq t ->
        buf_int buf 41;
        TransferReply.write buf t

      | TransferQueueReq t ->
        buf_int buf 43;
        TransferQueue.write buf t

      | PlaceInQueueReplyReq t ->
        buf_int buf 44;
        PlaceInQueueReply.write buf t
      | UploadFailedReq t ->
        buf_int buf 46;
        UploadFailed.write buf t
      | TransferQueueFailedReq t ->
        buf_int buf 50;
        TransferQueueFailed.write buf t
      | PlaceInQueueRequestReq t ->
        buf_int buf 51;
        PlaceInQueueRequest.write buf t

      | FileSearchRequestReq (search_id, search_term) ->
          buf_int buf 8;
          buf_int buf search_id;
          buf_string buf search_term
          
      | FileSearchResultReq t -> buf_int buf 9; FileSearchResult.write buf t
      | UserInfoRequestReq  t -> buf_int buf 15; UserInfoRequest.write buf t
      | UserInfoResponseReq t -> buf_int buf 16; UserInfoResponse.write buf t
      | SharedFileListReq   t -> buf_int buf 5; SharedFileList.write   buf t
          
      | UnknownReq (opcode, s) -> 
          buf_int buf opcode;
          Buffer.add_string buf s
      
  end

  (* The proto seems to have developed some substates/irregularities
     along the years; 2000's code used a single parsing function;
     nowadays keeping that seems more cumbersome but doable and done,
     see comments. TODO re-implement differently?  *)
  let soulseek_handler_generic
        if_next_msg_len_given_by_parser_ref allow_1byte_opcodes
        parse  f  sock  nread =
    (* "if_next_msg_len_give_by_parser_ref" arg is of type "int option ref",
       is passed to the parse func so it sets None if this soulseek handler
       should resolve the msg len by reading an integer in msg front saying so,
       or sets Some <n> to indicate msg len of next expected msg. 
       This is needed for both
       - being able to handle FileTransferInit msg right after PeerInit F
         that comes without an integer indicating msg_len in front:
         because FileTransferInit comes "piggybacked" in the sense that the
         TcpBufferedSocket.READ_DONE event that signals the reception of the
         message from the wire and passing it to this soulseek handler,
         will receive, read and pass both messages at once:
         the FileTransferInit and the PeerInit F in front. Because of that this
         soulseek handler has no other way of being able to read both
         for things to work.
         Other messages with similar characteristics such as FileOffset,
         or even again a FileTransferInit but sent not with a PeerInitF
         but after a ConnectToPeerF negotiation, are not received at the same
         time since there are other messages in between the init F one
         and the special one, so we have a chance while handling those
         between the two of calling set_reader to set a different
         handler parser in time for the special msg, e.g. FileOffset.
         Hence and as a conclusion, this param is necessary, is dedicated,
         to handling FileTransferInit messages right affter PeerInit
         for F connections because we can not select
         a dedicated different parser for the piggybacked FileTransferInit.
       - finally, this param is needed for keeping the general interest
         of making this soulseek handler generic enough for all needs
         (C2S, S2C, ...) and reuse code, if possible

       "allow_1byte_opcodes" boolean so opcode 1 behaves differently in c2c
       (true value) from the rest of opcodes

       "parse" is the opcode-to-message parser func, all messages have an opcode
       except C2C.FileTransferInit and C2C.FileOffset, that also have other
       special characteristics such as not having a message length integer
       in front, or happening only in F connections

       "f" is the message handler to perform message related actions:
       e.g. SlskClients.client_to_client etc

       ... the above arguments are passed from TcpBufferedSocket.set_reader
       in a partial evaluation fashion then, while sock and nread params
       will be passed after TcpBufferedSocket.READ_DONE events to actually
       run this (preconfigured due to partial evaluation) function after
       each read from the socket.

    *)
    let b = TcpBufferedSocket.buf sock in
    (* Below loops and partial_read
       help debugging how we consume all data arrived in this READ_DONE event *)
    let loops = ref 0 in
    let partial_read = ref 0 in
    try
      while b.len >= 4 do
        loops := !loops +1;
        (match !if_next_msg_len_given_by_parser_ref with
        | Some msg_len ->
          if b.len >= 0 + msg_len then begin
             let opcode =
               try
                 get_int (Bytes.to_string b.buf) (b.pos+0)
               with e ->
                 lprintf_nl "%s: exception extracting opcode (no msg len version)"
                             __FUNCTION__; raise e
             in
             let data =
               try
                 String.sub (Bytes.to_string b.buf) (b.pos+4) (msg_len-4)
               with e ->
                 lprintf_nl "%s: exception extracting data part (no msg len version)"
                             __FUNCTION__;
                 raise e
             in
             (*Debug:*)
             if !verbose_msg_servers || !verbose_msg_clients then begin
               lprintf "\n____FullMessage: Opcode/DataFirst4BytesAsInt=%d. 0+msg_len=%d nread(%d)=%d/%d\n"
                        opcode (0+msg_len) !loops !partial_read nread;
               AnyEndian.dump (
                 String.sub (Bytes.to_string b.buf) (b.pos) (msg_len+0)
               );
               let bb = Buffer.create 100 in TcpBufferedSocket.stats bb sock;
               lprintf "‾‾‾\n"; 
             end;
             partial_read := !partial_read + msg_len;
             (*end Debug.*)
             buf_used b (msg_len + 0);
             let t =
               try
                 parse if_next_msg_len_given_by_parser_ref opcode data
               with e ->
                 lprintf_nl "%s: exception parsing opcode and data to soulseek message (no msg len version)"
                             __FUNCTION__;
                 raise e
             in
             (try
               f t sock
              with e ->
               lprintf_nl "%s: exception handling parsed soulseek message (no msg len version)"
                           __FUNCTION__;
               raise e
             )
          end
        | None ->
          (* So msg_len is given by the int in front: *)
          let msg_len =
            try
              get_int (Bytes.to_string b.buf) b.pos
            with e ->
              lprintf_nl "%s: exception extracting msg_len" __FUNCTION__;
              raise e
          in
          if msg_len > !!message_len_max
            then failwith (Printf.sprintf "%s: exception due to received msg with length over %d bytes configured limit"
                                          __FUNCTION__ !!message_len_max);
          if b.len >= (4 + msg_len) then
            begin
              let opcode_firstbyte =
                try
                int_of_char (String.sub (Bytes.to_string b.buf) (b.pos+4) 4).[0]
                with e -> (
                  lprintf_nl "%s: exception extracting 1st byte opcode from msg; msg_len=%d"
                              __FUNCTION__ msg_len;
                  AnyEndian.dump (String.sub
                                    (Bytes.to_string b.buf) (b.pos+0) (4+msg_len)
                  );
                  raise e
                )
              in
              let opcode, opcode_offset =
                (* PeerPierceFirewall and PeerInit messages use 1 byte only for
                   opcode and are the only ones where first byte has a decimal
                   value of 0 and 1 respectively;
                   rest of the c2c or s2c messages have 4 bytes opcodes and
                   no other c2c or s2c message opcode (4 bytes)
                   has first byte with decimal value 0 or 1
                   since there are less than 256 typse of different messages
                   in each group;
                   note: in the case of s2c messages it is true that there are
                         two messages that jump to opcode values over 1k:
                         1001 and 1003, but again those values when represented
                         base 256 have nor 0 neither 1 as values for 1st byte
                   The conditions explained above make things considerably
                   easier, so:
                 *)
                try
                  if allow_1byte_opcodes &&
                     ( opcode_firstbyte = 0 || opcode_firstbyte = 1 )
                  then opcode_firstbyte, 1
                  else let opcode_fourbytes =
                          get_int (Bytes.to_string b.buf) (b.pos+4)
                       in
                       (* Rest of messages use 4 bytes opcodes *)
                       opcode_fourbytes, 4
                with e -> lprintf_nl "%s: exception extracting opcode when allow_1byte_opcodes=%b, opcode_firstbyte=%d"
                          __FUNCTION__
                          allow_1byte_opcodes opcode_firstbyte;
                          raise e
              in
              let data = 
                try
                  String.sub
                    (Bytes.to_string b.buf)
                    (b.pos+4+opcode_offset)
                    (msg_len-opcode_offset)
                with e ->
                  lprintf_nl "%s: exception extracting data part"
                              __FUNCTION__;
                  raise e
              in
              let data_and_prefix =
                try
                  String.sub (Bytes.to_string b.buf) (b.pos+0) (msg_len+4)
                with e ->
                  lprintf_nl "%s: exception extracting data_and_prefix part (for debugging)"
                              __FUNCTION__;
                  raise e
              in
              buf_used b (msg_len + 4);

              (*Debug:*)
              if !verbose_msg_servers || !verbose_msg_clients then begin
                lprintf "\n____FullMessage: Opcode=%d. 4+msg_len=%d nread(%d%s)=%d/%d\n"
                  opcode (msg_len+4) !loops (match !loops with
                                             | 1 -> "st"
                                             | 2 -> "nd"
                                             | 3 -> "rd"
                                             | _ -> "th") !partial_read nread;
                AnyEndian.dump data_and_prefix;
                let bb = Buffer.create 100 in
                TcpBufferedSocket.stats bb sock;
                lprintf "‾‾‾\n";
              end;
              partial_read := !partial_read + msg_len;
              (*end Debug.*)
              (*let next4bytes_if_any = if b.len >= 4 then Printf.sprintf "%d"
                 (get_int (String.sub (Bytes.to_string b.buf) (b.pos+0) 4) 0) else "-" in
                lprintf "‾‾‾%s\n" next4bytes_if_any; *)
              let t =
                try
                  parse if_next_msg_len_given_by_parser_ref opcode data
                with e ->
                  lprintf "%s: exception parsing opcode and data to soulseek message"
                           __FUNCTION__;
                  raise e
              in
              (try
                f t sock
               with e ->
                lprintf_nl "%s: exception handling parsed soulseek message"
                            __FUNCTION__;
                raise e
              )
            end
               (* break while loop; wait until next READ_DONE tcpBufferedSocket
                  event - the caller - to try again
                  looking for a complete message *)
          else raise Not_found
        )
      done
    with
    | Not_found -> ()
    | e ->
      lprintf_nl "%s while loop (sock:%s:%d, nread:%d) excepted %s at %s"
                 __FUNCTION__ (Ip.to_string (peer_ip sock)) (peer_port sock)
                 nread
                 (Printexc2.to_string e) __LOC__;
      raise e

let buf = Buffer.create 1000
      
(* Writers helpers *)
let server_msg_to_string t = 
  Buffer.reset buf;
  buf_int buf 0;
  C2S.write buf t;
  let s = Buffer.to_bytes buf in
  let len = Bytes.length s - 4 in
  str_int s 0 len;
  Bytes.to_string s

let client_msg_to_string if_insert_msg_len t = 
  Buffer.reset buf;
  if if_insert_msg_len then buf_int buf 0;
  C2C.write buf t;

  let s = Buffer.to_bytes buf in
  if if_insert_msg_len then begin
    let len = Bytes.length s - 4 in
    str_int s 0 len
  end;
  Bytes.to_string s

(* Writers *)    
let server_send sock t =

  let ip,port,_,_ = SlskGlobals.ip_port_from_sock sock in
  let ip_port = Printf.sprintf "%s:%s" ip port in
 
  let s = server_msg_to_string t in

  if !verbose_msg_servers then begin
      (* Sending to server *)
      lprintf_nl "OUT> Message sent to server %s:" ip_port;
      C2S.print t;
      lprintf "___FullMessage:";
      AnyEndian.dump s;
      let bb = Buffer.create 100 in TcpBufferedSocket.stats bb sock;
      lprintf "‾‾‾\n"

    end;
  
  write_string sock s

    
let client_send ?(if_insert_msg_len=true) sock t =

  let ip_port =
    try
      match peer_addr sock with 
      | (ip,port) -> Printf.sprintf "%s:%d" (Ip.to_string ip) port
      | _ -> ""
    with _ -> ""
  in

  let s = client_msg_to_string if_insert_msg_len t in

  if !verbose_msg_clients then begin
      lprintf_nl "OUT» Message sent to client %s:" ip_port;
      C2C.print t;
      lprintf "___FullMessage:";
      AnyEndian.dump s;
      let bb = Buffer.create 100 in TcpBufferedSocket.stats bb sock;
      lprintf "‾‾‾\n"
    end;
  
  write_string sock s

(* Initiators *)  
let init_peer_connection sock username conn_type token =
  (* PeerInit message, op code 1 *)
  let ip,port,ip_ok,port_ok = SlskGlobals.ip_port_from_sock sock in
  let ip_port =
    if ip_ok && port_ok
    then Printf.sprintf "%s:%s" ip port
    else ""
  in

  Buffer.reset buf;
  (match conn_type with
   | "P" | "F" ->
     C2C.write buf (
       PeerInitReq {name = username; conn_type = conn_type; token = token; }
     )
   | _ ->
     failwith "conn_type \"%s\" not recognized while sending PeerInit with %d token"
               conn_type token
  );
  
  let s = Buffer.to_bytes buf in
  let len = Bytes.length s - 4 in
  str_int s 0 len;
  write_bytes sock s ;

  if !verbose_msg_clients then begin
      lprintf "OUT» Message to client %s:\nC2C.PeerInit: name=%s, conn_type=%s, token=%d\n"
               ip_port username conn_type token;
      dump (Bytes.to_string s)
    end

let init_pierced_connection sock token =
  (* PeerPierceFirewall message, op code 0 and token
     from received ConnectToPeer msg from server *)
  let ip,port,ip_ok,port_ok = SlskGlobals.ip_port_from_sock sock in
  let ip_port = if ip_ok && port_ok then Printf.sprintf "%s:%s" ip port else ""
  in

  Buffer.reset buf;
  C2C.write buf (PeerPierceFirewallReq {token = token;});

  let s = Buffer.to_bytes buf in
  let len = Bytes.length s - 4 in
  str_int s 0 len;
  write_bytes sock s ;

  if !verbose_msg_clients then begin
      lprintf "OUT» Message to client %s:\nC2C.PeerPierceFirewall: token=%d\n"
               ip_port token;
      dump (Bytes.to_string s)
  end
    
  (* N.b. Below sends offset, but nowadays we download
     by asking peer to upload and then sending offset;
     so this block does not match well anymore.
     Also, req (token) is not used in offset messages anymore.
  Buffer.reset buf;
  buf_int buf req;
  buf_int64_32 buf pos;
  buf_int buf 0;
  let s = Buffer.contents buf in
  write_string sock s ;

  if !verbose_msg_clients then begin
      dump s;
      lprint_newline ()
    end
  *)



(*
  
1029504088.822192.168.0.2:37764->80.11.74.111:47624oflen30
ascii[ PEER
(22)(0)(0)(0)
(1)     CONNECTION TYPE
(8)(0)(0)(0)mldonkey
(1)(0)(0)(0)(70) "F"  looking for a file
(44)(1)(0)(0)         300 ?
] END OF THE FIRST MESSAGE

NOW, SEND THIS:
[
(103)(0)(0)(0)   the previous request
(0)(0)(0)(0)     ?
(0)(0)(0)(0)     ?
]
SENDING TO CLIENT:
TransferRequestReq 490 for Download of d:\documents and settings\administrator\my documents\incoming\mp3\kylie/Beth Orton - daybreaker - 10 - Thinking About Tomorrow.mp3 8014174
ascii: [(150)(0)(0)(0) ((0)(0)(0)(0)(0)(0)(0)(234)(1)(0)(0)(130)(0)(0)(0) d : \ d o c u m e n t s   a n d   s e t t i n g s \ a d m i n i s t r a t o r \ m y   d o c u m e n t s \ i n c o m i n g \ m p 3 \ k y l i e / B e t h   O r t o n   -   d a y b r e a k e r   -   1 0   -   T h i n k i n g   A b o u t   T o m o r r o w . m p 3 ^ I z(0)]
d
dec: [(150)(0)(0)(0)(40)(0)(0)(0)(0)(0)(0)(0)(234)(1)(0)(0)(130)(0)(0)(0)(100)(58)(92)(100)(111)(99)(117)(109)(101)(110)(116)(115)(32)(97)(110)(100)(32)(115)(101)(116)(116)(105)(110)(103)(115)(92)(97)(100)(109)(105)(110)(105)(115)(116)(114)(97)(116)(111)(114)(92)(109)(121)(32)(100)(111)(99)(117)(109)(101)(110)(116)(115)(92)(105)(110)(99)(111)(109)(105)(110)(103)(92)(109)(112)(51)(92)(107)(121)(108)(105)(101)(47)(66)(101)(116)(104)(32)(79)(114)(116)(111)(110)(32)(45)(32)(100)(97)(121)(98)(114)(101)(97)(107)(101)(114)(32)(45)(32)(49)(48)(32)(45)(32)(84)(104)(105)(110)(107)(105)(110)(103)(32)(65)(98)(111)(117)(116)(32)(84)(111)(109)(111)(114)(114)(111)(119)(46)(109)(112)(51)(94)(73)(122)(0)]

  From peer:
Unknown: opcode 46
ascii: [ v(0)(0)(0) d : \ d o c u m e n t s   a n d   s e t t i n g s \ a d m i n i s t r a t o r \ m y   d o c u m e n t s \ i n c o m i n g \ m p 3 \ k y l i e / B e t h   O r t o n   -   d a y b r e a k e r   -   0 9   -   T e d ' s   W a l t z . m p 3]
dec: [(118)(0)(0)(0)(100)(58)(92)(100)(111)(99)(117)(109)(101)(110)(116)(115)(32)(97)(110)(100)(32)(115)(101)(116)(116)(105)(110)(103)(115)(92)(97)(100)(109)(105)(110)(105)(115)(116)(114)(97)(116)(111)(114)(92)(109)(121)(32)(100)(111)(99)(117)(109)(101)(110)(116)(115)(92)(105)(110)(99)(111)(109)(105)(110)(103)(92)(109)(112)(51)(92)(107)(121)(108)(105)(101)(47)(66)(101)(116)(104)(32)(79)(114)(116)(111)(110)(32)(45)(32)(100)(97)(121)(98)(114)(101)(97)(107)(101)(114)(32)(45)(32)(48)(57)(32)(45)(32)(84)(101)(100)(39)(115)(32)(87)(97)(108)(116)(122)(46)(109)(112)(51)]
MESSAGE FROM PEER
Unused message from client:
Unknown: opcode 46
ascii: [ v(0)(0)(0) d : \ d o c u m e n t s   a n d   s e t t i n g s \ a d m i n i s t r a t o r \ m y   d o c u m e n t s \ i n c o m i n g \ m p 3 \ k y l i e / B e t h   O r t o n   -   d a y b r e a k e r   -   0 9   -   T e d ' s   W a l t z . m p 3]
dec: [(118)(0)(0)(0)(100)(58)(92)(100)(111)(99)(117)(109)(101)(110)(116)(115)(32)(97)(110)(100)(32)(115)(101)(116)(116)(105)(110)(103)(115)(92)(97)(100)(109)(105)(110)(105)(115)(116)(114)(97)(116)(111)(114)(92)(109)(121)(32)(100)(111)(99)(117)(109)(101)(110)(116)(115)(92)(105)(110)(99)(111)(109)(105)(110)(103)(92)(109)(112)(51)(92)(107)(121)(108)(105)(101)(47)(66)(101)(116)(104)(32)(79)(114)(116)(111)(110)(32)(45)(32)(100)(97)(121)(98)(114)(101)(97)(107)(101)(114)(32)(45)(32)(48)(57)(32)(45)(32)(84)(101)(100)(39)(115)(32)(87)(97)(108)(116)(122)(46)(109)(112)(51)]

From peer: Invalid_argument("String.sub")
Unknown: opcode 41
ascii: [(1)(0)(0)(0)(1) `(224) n(0)(0)(0)(0)(0)]
dec: [(1)(0)(0)(0)(1)(96)(224)(110)(0)(0)(0)(0)(0)]
MESSAGE FROM PEER
Unused message from client:
Unknown: opcode 41
ascii: [(1)(0)(0)(0)(1) `(224) n(0)(0)(0)(0)(0)]
dec: [(1)(0)(0)(0)(1)(96)(224)(110)(0)(0)(0)(0)(0)]

TransferRequestReq 1 for Download of c:\my music\tv/Hawaii_5-0[1].au 462217
ascii: [ 3(0)(0)(0) ((0)(0)(0)(0)(0)(0)(0)(1)(0)(0)(0)(31)(0)(0)(0) c : \ m y   
m u s i c \ t v / H a w a i i _ 5 - 0 [ 1 ] . a u(137)(13)(7)(0)]
dec: [(51)(0)(0)(0)(40)(0)(0)(0)(0)(0)(0)(0)(1)(0)(0)(0)(31)(0)(0)(0)(99)(58)(92
)(109)(121)(32)(109)(117)(115)(105)(99)(92)(116)(118)(47)(72)(97)(119)(97)(105)(
105)(95)(53)(45)(48)(91)(49)(93)(46)(97)(117)(137)(13)(7)(0)]

*)
  
(*
MESSAGE FROM PEER
TransferFailedReq 22 for Queued

From server (exception Not_found):
Unknown: opcode 36
ascii: [(10)(0)(0)(0) M O C O N D O D U O(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(217)(1)(0)(0) @(0)(0)(0)]
dec: [(10)(0)(0)(0)(77)(79)(67)(79)(78)(68)(79)(68)(85)(79)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(217)(1)(0)(0)(64)(0)(0)(0)]
Unused message from server:
Unknown: opcode 36
ascii: [(10)(0)(0)(0) M O C O N D O D U O(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(217)(1)(0)(0) @(0)(0)(0)]
dec: [(10)(0)(0)(0)(77)(79)(67)(79)(78)(68)(79)(68)(85)(79)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(217)(1)(0)(0)(64)(0)(0)(0)]

Unknown: opcode 36
ascii: [(9)(0)(0)(0) t i g u i d e a r(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(5)(0)(0)(0)(2)(0)(0)(0)]
dec: [(9)(0)(0)(0)(116)(105)(103)(117)(105)(100)(101)(97)(114)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(0)(5)(0)(0)(0)(2)(0)(0)(0)]


  *)
