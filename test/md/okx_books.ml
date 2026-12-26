(* Parsed incremental books channel, ids already rebased to int.
   https://www.okx.com/docs-v5/en/#order-book-trading-market-data-ws-order-book-channel *)
open Md

type levels = (string * string * string * string) list
type message = { action : string; prevSeqId : int; seqId : int; bids : levels; asks : levels }

let receive instrument (link : Session.link) { action; prevSeqId; seqId; bids; asks } =
  link.book (fun book ->
      let write () =
        let level side (price, size, _, _) =
          Resync.level book side ~price:(Instrument.to_ticks instrument (float_of_string price))
            ~size:(Instrument.to_lots instrument (float_of_string size))
        in
        List.iter (level Bid) bids;
        List.iter (level Ask) asks;
        Resync.commit book
      in
      match action with
      | "snapshot" when prevSeqId = -1 ->
          Resync.reset book;
          Resync.snapshot book ~seq:seqId;
          write ()
      | "update" when Resync.synced book && prevSeqId = Resync.seq book ->
          if seqId > prevSeqId then begin
            Resync.diff book ~first:(prevSeqId + 1) ~last:seqId;
            write ()
          end
          else if seqId = prevSeqId && List.is_empty bids && List.is_empty asks then ()
          else failwith "sequence reset"
      | _ -> failwith "missing predecessor")
