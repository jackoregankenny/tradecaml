open Pure

let quote () =
  Blind.ladder ~start:(fun () -> ()) (fun () past quotes ->
    Blind.Quotes.limit quotes 10;
    Blind.Quotes.bid quotes ~price:1 ~lots:(1 + Blind.Past.bid_at past ~price:1);
    Blind.Quotes.ask quotes ~price:2 ~lots:(1 + Blind.Past.ask_at past ~price:2))
