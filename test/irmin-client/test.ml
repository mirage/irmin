(*
 * Copyright (c) 2018-2022 Tarides <contact@tarides.com>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

open Irmin_client_unix
open Util
module Info = Info (Client.Info)

let () =
  let style_renderer = `None in
  Fmt_tty.setup_std_outputs ~style_renderer ();
  Logs.set_level (Some Logs.Error);
  Logs.set_reporter (Logs_fmt.reporter ())

module type R = sig
  val uri : Uri.t
  val kind : string
end

module Make (R : R) = struct
  let config = Irmin_client_unix.config R.uri

  module X = Irmin_mem.KV.Make (Irmin.Contents.String)
  module Store = Irmin_client_unix.Make (X)

  let suite () =
    let client = Client.Repo.v config in
    let clean ~config:_ = Client.Branch.remove client "main" in
    Irmin_test.Suite.create_generic_key ~name:R.kind
      ~store:(module Store)
      ~config ~clean ()
end

let error =
  Alcotest.testable (Fmt.using Error.to_string Fmt.string) (fun a b ->
      Error.to_string a = Error.to_string b)

let ping client () =
  let open Client in
  let client = client () in
  Logs.debug (fun l -> l "BEFORE PING");
  let r = ping client in
  Logs.debug (fun l -> l "AFTER PING");
  Alcotest.(check (result unit error)) "ping" (Ok ()) r

let with_pipe ?max_message_size f =
  let ic, oc = Lwt_io.pipe () in
  Lwt.finalize
    (fun () -> f (Conn.v ?max_message_size ic oc))
    (fun () -> Lwt.join [ Lwt_io.close ic; Lwt_io.close oc ])

let check_too_large len f =
  Lwt.try_bind
    (fun () -> timeout f)
    (fun _ -> Alcotest.failf "a message of %Ld bytes was accepted" len)
    (function
      | Irmin_server.Conn.Message_too_large l ->
          Alcotest.(check int64) "length" len l;
          Lwt.return_unit
      | exn -> Lwt.fail exn)

(* The length of a message is chosen by the peer: it must be checked before
   anything is allocated. *)
let message_size () =
  Lwt_eio.run_lwt @@ fun () ->
  let open Lwt.Syntax in
  let too_large ?max_message_size len =
    with_pipe ?max_message_size @@ fun conn ->
    let* () = Lwt_io.BE.write_int64 conn.oc len in
    let* () = Lwt_io.flush conn.oc in
    check_too_large len (fun () -> Conn.read conn Irmin.Type.string)
  in
  let* () = too_large 0x1_0000_0000L in
  let* () = too_large Int64.max_int in
  let* () = too_large ~max_message_size:16 17L in
  (* The length is unsigned: a negative one is longer than any limit *)
  let* () = too_large (-1L) in
  (* The limit is the same in both directions *)
  let* () =
    with_pipe ~max_message_size:16 @@ fun conn ->
    check_too_large 17L (fun () ->
        Conn.write conn Irmin.Type.string (String.make 17 'x'))
  in
  (* Nothing is written of a message which is too long, not even its header *)
  let* () =
    with_pipe ~max_message_size:16 @@ fun conn ->
    let request command = Conn.Request.v_header ~command in
    let* () =
      check_too_large 17L (fun () ->
          Conn.Request.write conn (request "long") Irmin.Type.string
            (String.make 17 'x'))
    in
    let* () = Conn.Request.write conn (request "short") Irmin.Type.string "x" in
    let+ { command } = timeout (fun () -> Conn.Request.read_header conn) in
    Alcotest.(check string) "command" "short" command
  in
  (* The same for a response, like the notification of a watch *)
  let* () =
    with_pipe ~max_message_size:16 @@ fun conn ->
    let header = Conn.Response.v_header ~status:0 in
    let* () =
      check_too_large 17L (fun () ->
          Conn.Response.write conn header Irmin.Type.string (String.make 17 'x'))
    in
    let* () = Conn.Response.write conn header Irmin.Type.string "x" in
    let* (_ : Conn.Response.header) =
      timeout (fun () -> Conn.Response.read_header conn)
    in
    let+ msg = timeout (fun () -> Conn.read conn Irmin.Type.string) in
    Alcotest.(check (result string error)) "response" (Ok "x") msg
  in
  (* Long messages are read by pieces *)
  with_pipe @@ fun conn ->
  let msg = String.init 200_000 (fun i -> Char.chr (i mod 256)) in
  let+ (), msg' =
    timeout @@ fun () ->
    Lwt.both
      (Conn.write conn Irmin.Type.string msg)
      (Conn.read conn Irmin.Type.string)
  in
  Alcotest.(check (result string error)) "long message" (Ok msg) msg'

(* Nothing longer than the handshake of the store is read before the handshake
   is checked, on both sides. *)
let handshake_size () =
  Lwt_eio.run_lwt @@ fun () ->
  let open Lwt.Syntax in
  let long =
    Int64.of_int
      (String.length (Conn.Handshake.V1.fingerprint (module Store)) + 1)
  in
  let* () =
    with_pipe @@ fun conn ->
    let* () = Lwt_io.BE.write_int64 conn.oc long in
    let* () = Lwt_io.flush conn.oc in
    check_too_large long (fun () -> Conn.Handshake.V1.check (module Store) conn)
  in
  with_pipe @@ fun conn ->
  (* The answer of the server is read first *)
  let* () = Lwt_io.BE.write_int64 conn.oc long in
  Lwt.try_bind
    (fun () -> timeout (fun () -> Conn.Handshake.V1.send (module Store) conn))
    (fun _ -> Alcotest.fail "a long handshake was read")
    (function
      | Error.Error msg ->
          Alcotest.(check string) "error" "invalid handshake" msg;
          Lwt.return_unit
      | exn -> Lwt.fail exn)

(* The server closes the connection of a client announcing a message which is
   too long, and goes on serving the other clients. *)
let oversized_request ~uri client () =
  ( Lwt_eio.run_lwt @@ fun () ->
    let open Lwt.Syntax in
    let* conn = raw_connection uri in
    let ic = conn.ic and oc = conn.oc in
    let* () = send_command conn "ping" in
    let* () = Lwt_io.BE.write_int64 oc 0x1_0000_0000L in
    let* () = Lwt_io.flush oc in
    let* header = timeout (fun () -> Conn.Response.read_header conn) in
    let* err = timeout (fun () -> Conn.Response.get_error conn header) in
    Alcotest.(check (option string))
      "error" (Some "ERROR message too large") err;
    let* closed =
      Lwt.try_bind
        (fun () -> timeout (fun () -> Lwt_io.read_char ic))
        (fun _ -> Lwt.return_false)
        (function End_of_file -> Lwt.return_true | exn -> Lwt.fail exn)
    in
    Alcotest.(check bool) "connection closed" true closed;
    Lwt_io.close ic );
  ping client ()

let too_large = function
  | Irmin_server.Conn.Message_too_large _ -> true
  | _ -> false

let closed = function Irmin.Closed -> true | _ -> false

let check_ping msg repo =
  Alcotest.(check (result unit error)) msg (Ok ()) (Client.ping repo)

let small_size = 4096

(* [f uri] with a server at [uri] whose messages have a small limit. Each
   test has its own socket: the server of another test may still be stopping. *)
let with_small_server ~clock name f =
  Eio.Switch.run @@ fun sw ->
  let uri = unix_uri name in
  start_server ~sw ~clock ~max_message_size:small_size "Sizes" uri;
  f uri

let client_message_size ~clock () =
  with_small_server ~clock "client-size.sock" @@ fun small_uri ->
  let repo = Client.Repo.v (Irmin_client_unix.config small_uri) in
  let t = Client.of_branch repo "sizes" in
  let value = String.make 1000 'x' in
  let set t step = Client.set_exn t ~info:Client.Info.none [ step ] value in
  set t "a";
  let small =
    Client.Repo.v (Irmin_client_unix.config ~max_message_size:256 small_uri)
  in
  let t' = Client.of_branch small "sizes" in
  (* Nothing is sent of a request which is too long: the client goes on *)
  check_raises "a long request was sent" too_large (fun () -> set t' "b");
  check_ping "ping after a long request" small;
  (* A client is closed when it cannot read an answer: what follows on the
     connection would not make sense. *)
  check_raises "a long answer was accepted" too_large (fun () ->
      Client.get t' [ "a" ]);
  check_raises "the client is still open" closed (fun () -> Client.ping small);
  (* The server answers with an error instead of a response which is too
     long for it, and the connection goes on. *)
  List.iter (set t) [ "1"; "2"; "3"; "4"; "5"; "6" ];
  check_raises "a long response was sent"
    (function Error.Error _ -> true | _ -> false)
    (fun () -> Client.export repo);
  check_ping "ping after a long response" repo

(* The server closes the connection when a request is too long for it. The
   client cannot go on with this connection: it is closed. *)
let server_message_size ~clock () =
  with_small_server ~clock "server-size.sock" @@ fun small_uri ->
  let repo = Client.Repo.v (Irmin_client_unix.config small_uri) in
  let t = Client.of_branch repo "sizes" in
  let any _ = true in
  check_raises "a long request was accepted" any (fun () ->
      Client.set_exn t ~info:Client.Info.none [ "a" ]
        (String.make 1_000_000 'x'));
  check_raises "the connection is still open" any (fun () -> Client.ping repo);
  check_raises "the client is still open" closed (fun () -> Client.ping repo)

exception Stop_workers

(* [with_watch_switch f] runs [f] with a switch for the notification workers
   of the server, which run forever, and cancels them afterwards. The watch
   switch cannot be unset: a later test whose server notifies watches must
   set its own. *)
let with_watch_switch f =
  try
    Eio.Switch.run @@ fun sw ->
    Irmin.Backend.Watch.set_watch_switch sw;
    f ();
    raise Stop_workers
  with Stop_workers -> ()

(* [await msg p] is the value of [p], or fails with [msg] if [p] is not
   resolved in time. *)
let await msg p =
  Eio.Fiber.first
    (fun () -> Eio.Promise.await p)
    (fun () ->
      Eio_unix.sleep timeout_delay;
      Alcotest.fail msg)

(* A notification which is too long for the server is not sent. The next
   ones are still received. *)
let watch_message_size ~clock () =
  with_small_server ~clock "watch-size.sock" @@ fun small_uri ->
  with_watch_switch @@ fun () ->
  let repo = Client.Repo.v (Irmin_client_unix.config small_uri) in
  let t = Client.of_branch repo "sizes" in
  Client.set_exn t ~info:Client.Info.none [ "a" ] "v";
  let head = Client.Head.get t in
  (* The longest name fitting in a request. Its notification is longer. *)
  let long =
    let size name =
      String.length
        (Irmin.Type.(
           unstage (to_bin_string (pair Store.branch_t Store.commit_key_t)))
           (name, Client.Commit.key head))
    in
    let overhead = size (String.make small_size 'b') - small_size in
    String.make (small_size - overhead) 'b'
  in
  let received = ref [] in
  let got_short, short = Eio.Promise.create () in
  let watch =
    Client.Branch.watch_all repo (fun branch _ ->
        received := branch :: !received;
        if branch = "short" then Eio.Promise.resolve short ())
  in
  Client.Branch.set repo long head;
  Client.Branch.set repo "short" head;
  await "The next notification is not received" got_short;
  Alcotest.(check (list string)) "notifications" [ "short" ] !received;
  Client.unwatch watch;
  List.iter (Client.Branch.remove repo) [ long; "short"; "sizes" ]

(* A notification which is too long for the client cannot be skipped, as it
   has not been read: the watch stops. *)
let client_watch_message_size ~clock () =
  with_small_server ~clock "cwatch-size.sock" @@ fun small_uri ->
  with_watch_switch @@ fun () ->
  let repo = Client.Repo.v (Irmin_client_unix.config small_uri) in
  let t = Client.of_branch repo "sizes" in
  Client.set_exn t ~info:Client.Info.none [ "a" ] "v";
  let head = Client.Head.get t in
  let small =
    Client.Repo.v (Irmin_client_unix.config ~max_message_size:256 small_uri)
  in
  let received = ref [] in
  let got_first, first = Eio.Promise.create () in
  let watch =
    Client.Branch.watch_all small (fun branch _ ->
        received := branch :: !received;
        if branch = "first" then Eio.Promise.resolve first ())
  in
  (* The watch works before the long notification *)
  Client.Branch.set repo "first" head;
  await "The first notification is not received" got_first;
  (* A watch with the default limit tells when the notifications are sent *)
  let got_short, short = Eio.Promise.create () in
  let sync =
    Client.Branch.watch_all repo (fun branch _ ->
        if branch = "short" then Eio.Promise.resolve short ())
  in
  let long = String.make 300 'b' in
  Client.Branch.set repo long head;
  Client.Branch.set repo "short" head;
  await "The notifications are not sent" got_short;
  Eio.Time.sleep clock 0.1;
  Alcotest.(check (list string)) "notifications" [ "first" ] !received;
  Client.unwatch watch;
  Client.unwatch sync;
  check_ping "ping after a long notification" small;
  List.iter (Client.Branch.remove repo) [ "first"; long; "short"; "sizes" ]

(* A limit which is too short for the handshake, or longer than a string, is
   refused. *)
let invalid_message_size () =
  let invalid = function Invalid_argument _ -> true | _ -> false in
  let small_uri = unix_uri "invalid-size.sock" in
  List.iter
    (fun max_message_size ->
      check_raises "client" invalid (fun () ->
          Client.Repo.v (Irmin_client_unix.config ~max_message_size small_uri));
      check_raises "server" invalid (fun () ->
          Lwt_eio.run_lwt @@ fun () ->
          Server.v ~max_message_size ~uri:small_uri (mem_config "Sizes")))
    [ 10; Sys.max_string_length + 1 ];
  check_raises "connection" invalid (fun () ->
      Conn.v ~max_message_size:(-1) Lwt_io.stdin Lwt_io.stdout)

let misc ~uri ~clock client =
  [
    ("ping", `Quick, ping client);
    ("message size", `Quick, message_size);
    ("handshake size", `Quick, handshake_size);
    ("oversized request", `Quick, oversized_request ~uri client);
    ("client message size", `Quick, client_message_size ~clock);
    ("server message size", `Quick, server_message_size ~clock);
    ("watch message size", `Quick, watch_message_size ~clock);
    ("client watch message size", `Quick, client_watch_message_size ~clock);
    ("invalid message size", `Quick, invalid_message_size);
  ]

let misc ~uri ~clock client = [ ("misc", misc ~uri ~clock client) ]

let unix_suite ~env () =
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let kind, uri = run_server ~sw ~clock `Unix_domain in
  let module Unix_socket = Make (struct
    let uri = uri
    let kind = kind
  end) in
  let tests = Unix_socket.suite () in
  let config = Irmin_client_unix.config uri in
  let client = Client.Repo.v config in
  let client () = Lwt_eio.run_lwt @@ fun () -> Client.dup client in
  Irmin_test.Store.run "irmin-server.unix" ~and_exit:false ~sleep:Eio_unix.sleep
    ~misc:(misc ~uri ~clock client)
    [ (`Quick, tests) ]

let tcp_suite ~env () =
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let module Tcp_socket = Make (struct
    let kind, uri = run_server ~sw ~clock `Tcp
  end) in
  let tests = Tcp_socket.suite () in
  Irmin_test.Store.run "irmin-server.tcp" ~and_exit:false ~sleep:Eio_unix.sleep
    ~misc:[]
    [ (`Quick, tests) ]

let websocket_suite ~env () =
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let module Websocket = Make (struct
    let kind, uri = run_server ~sw ~clock `Websocket
  end) in
  let tests = Websocket.suite () in
  Irmin_test.Store.run "irmin-server.ws" ~and_exit:false ~sleep:Eio_unix.sleep
    ~misc:[]
    [ (`Quick, tests) ]

let main ~env () =
  let suites =
    [ ("tcp", tcp_suite); ("unix", unix_suite); ("ws", websocket_suite) ]
  in
  match Sys.getenv_opt "ONLY" with
  | None -> List.iter (fun (_, suite) -> suite ~env ()) suites
  | Some suite_name -> (
      match List.assoc_opt suite_name suites with
      | Some suite -> suite ~env ()
      | None -> failwith ("Invalid selection: " ^ suite_name))

let () =
  Eio_main.run @@ fun env ->
  Lwt_eio.with_event_loop ~clock:env#clock @@ fun _ -> main ~env ()
