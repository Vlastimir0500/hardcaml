open! Import

(* A register which is not enabled must hold its value, whether that value came from the
   circuit, from [Cyclesim.Reg.of_bits] or from random initialization. *)

let create_sim ?(width = 8) ?(random = false) () =
  let data_width = width in
  let randomize = random in
  let open Signal in
  let clock = input "clock" 1 in
  let enable = input "enable" 1 in
  let q = reg (Reg_spec.create ~clock ()) ~enable (input "d" data_width) -- "q" in
  let config = Cyclesim.Config.trace_all in
  let config =
    if randomize
    then
      Cyclesim.Config.(
        add_random_initialization config Random_initializer.(create randomize_regs))
    else config
  in
  let sim =
    Circuit.create_exn ~name:"sim" [ output "o" q ] |> Cyclesim.create ~config
  in
  sim, Option.value_exn (Cyclesim.lookup_reg_by_name sim "q")
;;

let%expect_test "a value written to a disabled register is held" =
  let sim, q = create_sim () in
  Cyclesim.Reg.of_int q 75;
  for _ = 1 to 3 do
    Cyclesim.cycle sim;
    printf "%i\n" (Cyclesim.Reg.to_int q)
  done;
  [%expect
    {|
    75
    75
    75
    |}];
  (* It is still updated by the circuit as soon as it is enabled. *)
  Cyclesim.in_port sim "enable" := Bits.vdd;
  Cyclesim.in_port sim "d" := Bits.of_int_trunc ~width:8 12;
  Cyclesim.cycle sim;
  printf "%i\n" (Cyclesim.Reg.to_int q);
  [%expect {| 12 |}]
;;

let%expect_test "a value written to a wide disabled register is held" =
  let width = 171 in
  let sim, q = create_sim ~width () in
  let value = Bits.ones width in
  Cyclesim.Reg.of_bits q value;
  Cyclesim.cycle sim;
  printf "%b\n" (Bits.equal value (Cyclesim.Reg.to_bits q));
  [%expect {| true |}]
;;

let%expect_test "a random initial value is held while the register is disabled" =
  let sim, q = create_sim ~width:171 ~random:true () in
  let initial = Cyclesim.Reg.to_bits q in
  for _ = 1 to 3 do
    Cyclesim.cycle sim;
    printf "%b\n" (Bits.equal initial (Cyclesim.Reg.to_bits q))
  done;
  [%expect
    {|
    true
    true
    true
    |}]
;;
