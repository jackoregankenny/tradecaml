open Md

let () =
  (* Time stands still during this synchronous subscription. *)
  let clock : Session.clock =
    { now = (fun () -> 0.); after = (fun _ _ -> ignore); random = (fun () -> 0.) }
  in
  let connect (link : Session.link) =
    link.opened ();
    link.book (fun book ->
        Resync.snapshot book ~seq:40;
        Resync.level book Bid ~price:100 ~size:3;
        Resync.commit book);
    link.trades (fun tape -> Trades.append tape ~time:1. ~price:100. ~size:2. ~side:Sell);
    fun () -> ()
  in
  let depth = Depth.create () and tape = Trades.create () in
  let session = Session.create clock { connect; snapshot = None } ~depth ~tape in
  Session.start session;
  assert (Session.status session = Live && Depth.best_bid depth = 100);
  Session.stop session;
  assert (Session.status session = Stopped && Trades.length tape = 1)
