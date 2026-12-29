let src = Logs.Src.create "msendmail"

module Log = (val Logs.src_log src : Logs.LOG)
open Colombe

module Miou_scheduler = Sigs.Make (struct
  type 'a t = 'a
end)

exception Timeout

let within ~timeout fn =
  let prm0 =
    Miou.async @@ fun () ->
    Mkernel.sleep timeout ;
    raise Timeout in
  let prm1 = Miou.async fn in
  match Miou.await_first [ prm0; prm1 ] with
  | Ok value -> Some value
  | Error Timeout -> None
  | Error exn -> raise exn

let _5m = 300_000_000_000

let with_timeout ?(timeout = _5m) { Colombe.Sigs.rd; wr } =
  let expired = ref false in
  let protect ~default fn =
    if not !expired
    then (
      match within ~timeout fn with
      | Some value -> value
      | None ->
          expired := true ;
          Log.warn (fun m -> m "The SMTP server does not respond, give up") ;
          default)
    else default in
  let default = Miou_scheduler.inj `End in
  let rd flow buf off len = protect ~default @@ fun () -> rd flow buf off len in
  let default = Miou_scheduler.inj () in
  let wr flow str off len = protect ~default @@ fun () -> wr flow str off len in
  { Colombe.Sigs.rd; wr }

let miou =
  let open Miou_scheduler in
  let bind x fn = (Fun.compose fn prj) x in
  let return = inj in
  { Sigs.bind; return }

type error = [ `Msg of string | Sendmail_with_starttls.error ]

let open_sendmail_error = function
  | Ok _ as v -> v
  | Error (#Sendmail.error as err) -> Error err

let open_sendmail_with_starttls_error = function
  | Ok _ as v -> v
  | Error (#Sendmail_with_starttls.error as err) -> Error err

let open_error = function Ok _ as v -> v | Error (#error as err) -> Error err
let error_msgf fmt = Fmt.kstr (fun msg -> Error (`Msg msg)) fmt
let ( let* ) = Result.bind

type flow = {
  fd : Mnet.TCP.direct Mnet.TCP.flow;
  mutable pending : string list;
  mutable pos : int;
}

let flow_of_fd fd = { fd; pending = []; pos = 0 }

let rec rd flow buf off len =
  match flow.pending with
  | [] ->
      begin match Mnet.TCP.read flow.fd with
      | Ok strs ->
          let strs = List.filter (fun str -> String.length str > 0) strs in
          if strs = []
          then `End
          else begin
            flow.pending <- strs ;
            flow.pos <- 0 ;
            rd flow buf off len
          end
      | Error (`Eof | `Refused) -> `End
      end
  | str :: rest ->
      let len = Int.min len (String.length str - flow.pos) in
      Bytes.blit_string str flow.pos buf off len ;
      if flow.pos + len = String.length str
      then begin
        flow.pending <- rest ;
        flow.pos <- 0
      end
      else flow.pos <- flow.pos + len ;
      `Len len

let tcp =
  let open Miou_scheduler in
  let rd flow buf off len = inj (rd flow buf off len) in
  let wr flow str off len =
    try Mnet.TCP.write flow.fd str ~off ~len
    with Mnet.TCP.Closed_by_peer | Mnet.TCP.Connection_refused -> () in
  let wr flow str off len = inj (wr flow str off len) in
  { Colombe.Sigs.rd; wr }

let tls =
  let open Miou_scheduler in
  let rd flow buf off len =
    match Mnet_tls.read flow buf ~off ~len with
    | 0 -> inj `End
    | len -> inj (`Len len) in
  let wr flow str off len = inj (Mnet_tls.write flow str ~off ~len) in
  { Colombe.Sigs.rd; wr }

let authenticator : (_, error) result Miou.Lazy.t =
  Miou.Lazy.from_fun Ca_certs_nss.authenticator

let tls_config user's_tls_config user's_authenticator =
  match user's_tls_config with
  | Some cfg -> Ok cfg
  | None ->
      let* authenticator =
        match (Miou.Lazy.force authenticator, user's_authenticator) with
        | Ok authenticator, None -> Ok authenticator
        | _, Some authenticator -> Ok authenticator
        | (Error _ as err), None -> err in
      Tls.Config.client ~authenticator ()

let pp_error ppf = function
  | #Sendmail_with_starttls.error as err ->
      Sendmail_with_starttls.pp_error ppf err
  | `Msg msg -> Fmt.string ppf msg

let submit ?encoder ?decoder ?queue he ~destination:dst ?port ~domain
    ?cfg:user's_tls_config ?authenticator:user's_authenticator ?authentication
    ?timeout sender recipients stream =
  let ports = match port with None -> [ 465; 587 ] | Some port -> [ port ] in
  let into, bqueue = Flux.Sink.bqueue ~size:0x7ff in
  let* tls_cfg = tls_config user's_tls_config user's_authenticator in
  let kind = Mnet.TCP.direct in
  let* (_, port), flow = Mnet_happy_eyeballs.connect ~kind he dst ports in
  let protocol =
    if port = 587 then `With_starttls tls_cfg else `With_tls tls_cfg in
  match protocol with
  | `With_starttls cfg -> begin
      let ctx =
        Sendmail_with_starttls.Context_with_tls.make ?encoder ?decoder ?queue ()
      in
      let prm0 =
        Miou.async @@ fun () ->
        let finally = Flux.Bqueue.close in
        let resource = Miou.Ownership.create ~finally bqueue in
        Miou.Ownership.own resource ;
        Flux.Stream.into into stream ;
        Miou.Ownership.disown resource in
      let prm1 =
        Miou.async @@ fun () ->
        let finally = Mnet.TCP.close in
        let resource = Miou.Ownership.create ~finally flow in
        Miou.Ownership.own resource ;
        let seq = Flux.Bqueue.to_seq bqueue in
        let dispenser = Seq.to_dispenser seq in
        let dispenser = Fun.compose Miou_scheduler.inj dispenser in
        let result =
          Sendmail_with_starttls.sendmail miou
            (with_timeout ?timeout tcp)
            (flow_of_fd flow) ctx cfg ?authentication ~domain sender recipients
            dispenser
          |> Miou_scheduler.prj
          |> open_sendmail_with_starttls_error
          |> open_error in
        Miou.Ownership.release resource ;
        result in
      match (Miou.await prm0, Miou.await prm1) with
      | Ok (), Ok (Ok ()) -> Ok ()
      | Error exn, _ ->
          error_msgf "Unexpected exception from the given email stream: %s"
            (Printexc.to_string exn)
      | Ok (), Ok (Error _ as err) -> err
      | Ok (), Error exn ->
          error_msgf "Unexpected exception from the sendmail process: %s"
            (Printexc.to_string exn)
    end
  | `With_tls cfg -> begin
      let host =
        match Ipaddr.of_string dst with
        | Ok _ -> None
        | Error _ ->
        match Result.bind (Domain_name.of_string dst) Domain_name.host with
        | Ok host -> Some host
        | Error _ -> None in
      let finally = Mnet.TCP.close in
      let res0 = Miou.Ownership.create ~finally flow in
      Miou.Ownership.own res0 ;
      let flow' = Mnet_tls.client_of_fd cfg ?host flow in
      Miou.Ownership.disown res0 ;
      let ctx = Colombe.State.Context.make ?encoder ?decoder () in
      let prm0 =
        Miou.async @@ fun () ->
        let finally = Flux.Bqueue.close in
        let resource = Miou.Ownership.create ~finally bqueue in
        Miou.Ownership.own resource ;
        Flux.Stream.into into stream ;
        Miou.Ownership.disown resource in
      let prm1 =
        Miou.async @@ fun () ->
        let finally = Mnet_tls.close in
        let resource = Miou.Ownership.create ~finally flow' in
        Miou.Ownership.own resource ;
        let seq = Flux.Bqueue.to_seq bqueue in
        let dispenser = Seq.to_dispenser seq in
        let dispenser = Fun.compose Miou_scheduler.inj dispenser in
        let result =
          Sendmail.sendmail miou
            (with_timeout ?timeout tls)
            flow' ctx ~domain ?authentication sender recipients dispenser
          |> Miou_scheduler.prj
          |> open_sendmail_error
          |> Result.map_error (fun err -> (err :> error))
          |> open_error in
        Miou.Ownership.release resource ;
        result in
      match (Miou.await prm0, Miou.await prm1) with
      | Ok (), Ok (Ok ()) -> Ok ()
      | Error exn, _ ->
          error_msgf "Unexpected exception from the given email stream: %s"
            (Printexc.to_string exn)
      | Ok (), Ok (Error err) -> Error err
      | Ok (), Error exn ->
          error_msgf "Unexpected exception from the sendmail process: %s"
            (Printexc.to_string exn)
    end

let rec clean_up orphans =
  match Miou.care orphans with
  | Some None | None -> ()
  | Some (Some prm) ->
      let _ = Miou.await prm in
      clean_up orphans

let rec terminate orphans =
  match Miou.care orphans with
  | Some None ->
      Miou.yield () ;
      terminate orphans
  | None -> ()
  | Some (Some prm) ->
      let _ = Miou.await prm in
      terminate orphans

type tx =
  Colombe.Reverse_path.t
  * Colombe.Forward_path.t
  * (unit, Sendmail_with_starttls.error) result

let many ?encoder ?decoder ?queue he ~destination:dst ?(port = 25) ~domain
    ?cfg:user's_tls_config ?authenticator:user's_authenticator ?authentication
    ?timeout txs seq =
  let* tls_cfg = tls_config user's_tls_config user's_authenticator in
  let kind = Mnet.TCP.direct in
  let* _, flow =
    match dst with
    | `Host domain_name ->
        Mnet_happy_eyeballs.connect_host ~kind he domain_name [ port ]
    | `Ips ipaddrs ->
        let dsts = List.map (fun ipaddr -> (ipaddr, port)) ipaddrs in
        Mnet_happy_eyeballs.connect_ip ~kind he dsts in
  let ctx =
    Sendmail_with_starttls.Context_with_tls.make ?encoder ?decoder ?queue ()
  in
  let finally = Mnet.TCP.close in
  let resource = Miou.Ownership.create ~finally flow in
  Miou.Ownership.own resource ;
  let orphans = Miou.orphans () in
  let fn stream =
    clean_up orphans ;
    let into, q = Flux.Sink.bqueue ~size:0x7ff in
    let seq = Flux.Bqueue.to_seq q in
    let dispenser = Seq.to_dispenser seq in
    let dispenser = Fun.compose Miou_scheduler.inj dispenser in
    let _ =
      Miou.async ~orphans @@ fun () ->
      let finally = Flux.Bqueue.close in
      let resource = Miou.Ownership.create ~finally q in
      Miou.Ownership.own resource ;
      Flux.Stream.into into stream ;
      Miou.Ownership.release resource in
    dispenser in
  let seq = Seq.map fn seq in
  (* NOTE(dinosaure): should we let the user to decide how many seconds we should wait? *)
  let result =
    Sendmail_with_starttls.many miou
      (with_timeout ?timeout tcp)
      (flow_of_fd flow) ctx tls_cfg ?authentication ~domain txs seq
    |> Miou_scheduler.prj
    |> open_sendmail_with_starttls_error in
  terminate orphans ;
  Miou.Ownership.release resource ;
  result

let sendmail ?encoder ?decoder ?queue he ~destination:dst ?(port = 25) ~domain
    ?cfg:user's_tls_config ?authenticator:user's_authenticator ?authentication
    ?timeout sender recipients stream =
  let into, bqueue = Flux.Sink.bqueue ~size:0x7ff in
  let* tls_cfg = tls_config user's_tls_config user's_authenticator in
  let kind = Mnet.TCP.direct in
  let* _, flow =
    match dst with
    | `Host domain_name ->
        Mnet_happy_eyeballs.connect_host ~kind he domain_name [ port ]
    | `Ips ipaddrs ->
        let dsts = List.map (fun ipaddr -> (ipaddr, port)) ipaddrs in
        Mnet_happy_eyeballs.connect_ip ~kind he dsts in
  let ctx =
    Sendmail_with_starttls.Context_with_tls.make ?encoder ?decoder ?queue ()
  in
  let prm0 =
    Miou.async @@ fun () ->
    let finally = Flux.Bqueue.close in
    let resource = Miou.Ownership.create ~finally bqueue in
    Miou.Ownership.own resource ;
    Flux.Stream.into into stream ;
    Miou.Ownership.disown resource in
  let prm1 =
    Miou.async @@ fun () ->
    let finally = Mnet.TCP.close in
    let resource = Miou.Ownership.create ~finally flow in
    Miou.Ownership.own resource ;
    let seq = Flux.Bqueue.to_seq bqueue in
    let dispenser = Seq.to_dispenser seq in
    let dispenser = Fun.compose Miou_scheduler.inj dispenser in
    let result =
      Sendmail_with_starttls.sendmail miou
        (with_timeout ?timeout tcp)
        (flow_of_fd flow) ctx tls_cfg ?authentication ~domain sender recipients
        dispenser
      |> Miou_scheduler.prj
      |> open_sendmail_with_starttls_error in
    Miou.Ownership.release resource ;
    result in
  match (Miou.await prm0, Miou.await prm1) with
  | Ok (), Ok (Ok ()) -> Ok ()
  | Error exn, _ ->
      error_msgf "Unexpected exception from the given email stream: %s"
        (Printexc.to_string exn)
  | Ok (), Ok (Error err) -> Error err
  | Ok (), Error exn ->
      error_msgf "Unexpected exception from the sendmail process: %s"
        (Printexc.to_string exn)
