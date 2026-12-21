open! Basis.Rudiments
open! Basis
open I64

let test () =
  let rec test_pairs = function
    | [] -> ()
    | (x, y) :: pairs' -> begin
        File.Fmt.stdout
        |> pp x
        |> Fmt.fmt " / % "
        |> pp y
        |> Fmt.fmt " -> "
        |> pp (x / y)
        |> Fmt.fmt " "
        |> pp (x % y)
        |> Fmt.fmt "\n"
        |> ignore;
        test_pairs pairs'
      end
  in
  let pairs = [
    (6L, 1L);
    (6L, 2L);
    (6L, 3L);
    (6L, 4L);
    (6L, 5L);
    (6L, 6L);
    (6L, 7L);

    (6L, -1L);
    (6L, -2L);
    (6L, -3L);
    (6L, -4L);
    (6L, -5L);
    (6L, -6L);
    (6L, -7L);

    (-6L, 1L);
    (-6L, 2L);
    (-6L, 3L);
    (-6L, 4L);
    (-6L, 5L);
    (-6L, 6L);
    (-6L, 7L);

    (-6L, -1L);
    (-6L, -2L);
    (-6L, -3L);
    (-6L, -4L);
    (-6L, -5L);
    (-6L, -6L);
    (-6L, -7L);

  ] in
  test_pairs pairs

let _ = test ()
