
module Colors = struct
    type t = Red | Orange | Yellow | Green | Blue | Voilet
    let of_char = function 
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Voilet
        | _ -> assert false

    let pos = function 
        | Red -> 0
        | Orange -> 1
        | Yellow -> 2
        | Green -> 3
        | Blue -> 4
        | Voilet -> 5

    let to_char = function
        | Red -> 'r'
        | Orange -> 'o'
        | Yellow -> 'y'
        | Green -> 'g'
        | Blue -> 'b'
        | Voilet -> 'v'
end

module Robot = struct
    type t = {
        current_color:  Colors.t;
        jumps: int;
    }

    let create_robot = { current_color = Red; jumps = 0 }

    let rec jump color self =
        match color with 
        | [] -> self
        | h::t -> 
            let in_pos = self.current_color |> Colors.pos in
            let next_pos = Colors.pos h in
            let last_jump = if next_pos > in_pos then
                (next_pos - in_pos)
            else
                6 - in_pos + next_pos  in
            Printf.printf "current_color: %c, last_jump: %d\n" (self.current_color |> Colors.to_char) last_jump;
            jump t {current_color = h; jumps = self.jumps + last_jump}
end


let parse arr channel = 
    match input_line channel with 
    | line -> 
        String.trim line |> String.to_seq |> Seq.map Colors.of_char |> List.of_seq
    | exception End_of_file ->
        close_in channel;
        arr

let first = 
    let robot = Robot.create_robot in
    let colors = parse [] @@ open_in "../inputs/2.txt" 
    in
    let robot = Robot.jump colors robot
    in
    Printf.printf "jumps: %d\n" robot.jumps;
    ()

let cost a = 
    let of_val = Colors.pos a in
    match of_val with
    | 0 -> 6
    | x -> x

let second = 
    let robot = Robot.create_robot in
    let colors = parse [] @@ open_in "../inputs/2.txt" 
    |> List.sort (fun a b -> Stdlib.compare (cost b) @@ cost a)
    in
    let robot = Robot.jump colors robot
    in
    Printf.printf "second jumps: %d" robot.jumps;
    ()


let () = 
    first;;
    second;;
