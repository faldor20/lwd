(* Basic propagation test, run against the Picos backend. *)

let () =
  Picos_mux_fifo.run (fun () ->
    let x = Lwd.var 0 in
    let y = Lwd.map ~f:succ (Lwd.get x) in
    let o_y = Lwd.observe y in
    assert (Lwd.quick_sample o_y = 1);
    Lwd.set x 10;
    assert (Lwd.quick_sample o_y = 11);
    print_endline "ok")
;;
