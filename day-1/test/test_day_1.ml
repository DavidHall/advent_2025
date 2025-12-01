let test msg op x y = Printf.printf "%s: %d\n\n" msg (op x y)

open Day_1 

let () =
  test "add 1 1" add 1 1;
  test "sub 1 1" sub 1 1
