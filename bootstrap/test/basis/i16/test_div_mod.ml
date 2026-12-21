open! Basis.Rudiments
open! Basis
open I16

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
    (kv 6L, kv 1L);
    (kv 6L, kv 2L);
    (kv 6L, kv 3L);
    (kv 6L, kv 4L);
    (kv 6L, kv 5L);
    (kv 6L, kv 6L);
    (kv 6L, kv 7L);

    (kv 6L, kv (-1L));
    (kv 6L, kv (-2L));
    (kv 6L, kv (-3L));
    (kv 6L, kv (-4L));
    (kv 6L, kv (-5L));
    (kv 6L, kv (-6L));
    (kv 6L, kv (-7L));

    (kv (-6L), kv 1L);
    (kv (-6L), kv 2L);
    (kv (-6L), kv 3L);
    (kv (-6L), kv 4L);
    (kv (-6L), kv 5L);
    (kv (-6L), kv 6L);
    (kv (-6L), kv 7L);

    (kv (-6L), kv (-1L));
    (kv (-6L), kv (-2L));
    (kv (-6L), kv (-3L));
    (kv (-6L), kv (-4L));
    (kv (-6L), kv (-5L));
    (kv (-6L), kv (-6L));
    (kv (-6L), kv (-7L));

  ] in
  test_pairs pairs

let _ = test ()
