open! Basis.Rudiments
open! Basis
open Zint

let test () =
  let rec test_perms bit_op bit_op_name shifts xs = begin
    match xs with
    | [] -> ()
    | x :: xs' -> begin
        let () = List.iter ~f:(fun shift ->
          File.Fmt.stdout
          |> Fmt.fmt bit_op_name
          |> Fmt.fmt " ~shift:"
          |> Uns.pp shift
          |> Fmt.fmt " "
          |> fmt ~alt:true ~radix:Radix.Hex x
          |> Fmt.fmt " -> "
          |> fmt ~alt:true ~radix:Radix.Hex (bit_op ~shift x)
          |> Fmt.fmt "\n"
          |> ignore;
        ) shifts in
        let () = match xs' with
          | [] -> ()
          | _ -> File.Fmt.stdout |> Fmt.fmt "\n" |> ignore
        in
        test_perms bit_op bit_op_name shifts xs'
      end
  end in
  let shifts = [0L; 1L; 2L; 63L; 64L; 65L; 127L; 128L; 129L] in
  let xs = [
    of_string "-0x3_ffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "-0x2_ffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "-0x1_ffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "-0xffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "-0x7fff_0000_0000_ffff_0000_0000_0000_0000";

    of_string "-0x3_ffff_0000_0000_ffff";
    of_string "-0x2_ffff_0000_0000_ffff";
    of_string "-0x1_ffff_0000_0000_ffff";
    of_string "-0xffff_0000_0000_ffff";
    of_string "-0x7fff_0000_0000_ffff";

    neg k_3; neg k_2; neg k_1;
    zero;
    one; k_2; k_3;

    of_string "0x7fff_0000_0000_ffff";
    of_string "0xffff_0000_0000_ffff";
    of_string "0x1_ffff_0000_0000_ffff";
    of_string "0x2_ffff_0000_0000_ffff";
    of_string "0x3_ffff_0000_0000_ffff";

    of_string "0x7fff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "0xffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "0x1_ffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "0x2_ffff_0000_0000_ffff_0000_0000_0000_0000";
    of_string "0x3_ffff_0000_0000_ffff_0000_0000_0000_0000"
  ] in
  test_perms bit_sl "bit_sl" shifts xs;
  File.Fmt.stdout |> Fmt.fmt "\n" |> ignore;
  test_perms bit_sr "bit_sr" shifts xs

let _ = test ()
