(*let print_list list = 
    List.iter (Printf.printf "%d \n") list;
    list*)

let rec parse arr channel = 
    match input_line channel with 
        | line -> 
                let num = int_of_string line in
                parse (List.append arr [num]) channel
        | exception End_of_file ->
                close_in channel;
                arr

let rec count_of_element list hash_map =
    match list with
        | [] -> hash_map
        | h::t -> 
            let count_head = Hashtbl.find_opt hash_map h in
            (match count_head with
            | Some x -> Hashtbl.replace hash_map h (x + 1)
            | None -> Hashtbl.add hash_map h 1);
            count_of_element t hash_map



let compare_list (_a, c1) (_b, c2) =
    Stdlib.compare c2 c1

let first = 
    let list = parse [] @@ open_in "../inputs/1.txt" in
    let hash_map = Hashtbl.create 12345 in
    let product = count_of_element list hash_map |> Hashtbl.to_seq |> List.of_seq 
        |> List.sort compare_list 
        |> List.take 3
        |> List.fold_left (fun acc (id, _) -> acc * id)  1
    in
    Printf.printf "first_answer: %d \n" @@ product;
    ()

let second = 
    let list = parse [] @@ open_in "../inputs/1.txt" in
    let hash_map = Hashtbl.create 12345 in
    let product = count_of_element list hash_map |> Hashtbl.to_seq |> List.of_seq 
        |> List.sort compare_list 
        |> List.rev
        |> List.take 3
        |> List.fold_left (fun acc (id, _) -> acc * id)  1
    in
    Printf.printf "second: %d \n" @@ product;
    ()

let () = 
    first;;
    second;;
