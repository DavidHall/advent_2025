let file = "./input.txt"

(* let input = [
"L68";
"L30";
"R48";
"L5";
"R60";
"L55";
"L1";
"L99";
"R14";
"L82"
] *)

(* let input = [ "R150" ] *)

let read_line i = try Some (input_line i) with End_of_file -> None 

let lines_from_files filename = 
  let rec lines_from_files_aux i acc = match (read_line i) with 
    | None -> List.rev acc
    | Some s -> lines_from_files_aux i (s :: acc) in 
  lines_from_files_aux (open_in filename) [] 

type direction = 
        | Left 
        | Right


(* let direction_string d =
        match d with
        | Left -> "Left"
        | Right -> "Right" *)

let split_instruction instruction =
        let l = String.length instruction in    

        if (String.starts_with ~prefix:"L" instruction) then                
                (Left, int_of_string (String.sub instruction 1 (l - 1)))
        else
                (Right, int_of_string(String.sub instruction 1 (l - 1)))

(* let get_direction d =
  match d with
  (a, _) -> a *)

(* let apply_instruction_part_1 inst position =
  match inst with
  | (Left, a) -> 
    let tmp = (position - (a mod 100)) in
    if tmp < 0 then
      (100 - abs(tmp))
    else
      tmp
  | (Right, a) -> (position + (a mod 100)) mod 100 *)

let apply_instruction inst position =
  
  match inst with
  | (Left, a) -> 
    let tmp = (position - (a mod 100)) in
    let div = 
      match position with
      | 0 -> (a / 100)
      | _ -> ((100 - position) + a)  / 100 in
    if tmp < 0 then
      (div, (100 - abs(tmp)))
    else      
      (div,tmp)
  | (Right, a) -> (((a + position)/100), (position + (a mod 100)) mod 100)

let solver instructions =
  let rec solver_aux insts position count_zeros =
    match insts with
    | h :: rest ->
      let (div,n) = apply_instruction h position in

      (* Printf.printf "Current pos: %i, Current div: %i, Total: %i\n" n div (count_zeros + div); *)
      (* if n = 0 then
        solver_aux rest n (count_zeros + div)      
      else *)
        solver_aux rest n (count_zeros + div)     
    | [] -> count_zeros in 

  solver_aux instructions 50 0

let () = 
  let result_int = lines_from_files file
  (* let result_int = input *)
  |> List.map (split_instruction) in

  let result = solver result_int in      
  

  Printf.printf "%i\n" result
  (*|> List.map (get_direction)
  |> List.map (direction_string)
  |> List.iter (Printf.printf "%s\n")*)

