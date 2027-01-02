open! Basis.Rudiments
open! Basis
open U256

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
  let shifts = [0L; 1L; 2L; 63L; 64L; 65L; 127L; 128L; 129L; 255L; 256L; 257L] in
  let xs = [
    zero;
    one; of_string "2"; of_string "3";

    of_string "0xffff_ffff_ffff_ffff_0000_0000_0000_0000_ffff_ffff_ffff_ffff_0000_0000_0000_0000";
    of_string "0x0000_0000_0000_0000_ffff_ffff_ffff_ffff_0000_0000_0000_0000_ffff_ffff_ffff_ffff";
  ] in
  test_perms bit_sl "bit_sl" shifts xs;
  File.Fmt.stdout |> Fmt.fmt "\n" |> ignore;
  test_perms bit_sr "bit_sr" shifts xs

let _ = test ()
