open Check

let () =
  ignore (Unix.alarm 38);
  List.iter (fun ((_,v) as version) ->
      List.iter (fun accepted ->
          test (v ^ if accepted then " accepted" else " connected") (fun () ->
              Cases.logging version accepted;
              Cases.rules version accepted;
              Cases.damage version accepted;
              Cases.timers version accepted;
              Cases.answers version accepted;
              Cases.interface version accepted;
              Fields.read version accepted;
              Fields.write version accepted;
              for seed = 1 to 12 do
                trial version accepted seed;
                Noise.trial version accepted seed;
                Connection.trial (fst version) (if accepted then seed else seed+12)
              done))
        [false;true]) versions;
  test "allocation" Allocation.check
