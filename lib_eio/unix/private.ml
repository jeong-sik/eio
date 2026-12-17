[@@@alert "-unstable"]

open Eio.Std
open Types

module Signal_fd = struct
  type t = Unix.file_descr

  external eio_init_signals : unit -> Unix.file_descr = "eio_unix_init_signals"
  external eio_override_signal_handler : int -> unit = "eio_unix_override_signal_handler"

  let get_singleton =
    let lock = Mutex.create () in
    let fd = lazy (eio_init_signals ()) in
    fun () -> Mutex.protect lock (fun () -> Lazy.force fd)

  let rec ack fd =
    let buf = Bytes.create 8 in   (* Read up to 8 events at a time *)
    try
      ignore (Unix.read fd buf 0 (Bytes.length buf) : int)
    with
    | Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> ()
    | Unix.Unix_error (EINTR, _, _) -> ack fd   (* Interrupted before reading; try again *)

  let set_signal sig_num sig_beh =
    Sys.set_signal sig_num sig_beh;
    match sig_beh with
    | Signal_handle _ ->
      ignore (get_singleton () : t);
      eio_override_signal_handler sig_num
    | _ -> ()
end

type _ Effect.t +=
  | Await_readable : Unix.file_descr -> unit Effect.t
  | Await_writable : Unix.file_descr -> unit Effect.t
  | Get_monotonic_clock : Eio.Time.Mono.ty r Effect.t
  | Pipe : Switch.t -> (source_ty r * sink_ty r) Effect.t

let await_readable fd = Effect.perform (Await_readable fd)
let await_writable fd = Effect.perform (Await_writable fd)

let pipe sw = Effect.perform (Pipe sw)

module Rcfd = Rcfd
module Fork_action = Fork_action
module Thread_pool = Thread_pool

external eio_readlinkat : Unix.file_descr -> string -> Cstruct.t -> int = "eio_unix_readlinkat"

let read_link_unix fd path =
  match fd with
  | None -> Unix.readlink path
  | Some fd ->
    let rec aux size =
      let buf = Cstruct.create_unsafe size in
      let len = eio_readlinkat fd path buf in
      if len < size then Cstruct.to_string ~len buf
      else aux (size * 4)
    in
    aux 1024

let read_link fd path = Fd.use_exn_opt "readlink" fd (fun fd -> read_link_unix fd path)
