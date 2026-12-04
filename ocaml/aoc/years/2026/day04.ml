open Tools

let is_question_mark char =
  Char.equal '?' char

let make_puzzle barcode =
  Array.of_seq (String.to_seq barcode)
 
let resolve barcode pattern_size =
  let barcode_size = String.length barcode in
  let puzzle = make_puzzle barcode in

  (*
  * try resolve instruction : resolving one instructions unlocks 
  * a part of the puzzle, restart resolution on updated puzzle. 
  * In case of conflict, resolution is imposible
  *)
  let rec aux index =
    if index + pattern_size >= barcode_size then 
      Some(puzzle)
    else
      let next_index = index + pattern_size in

      let c1 = Array.get puzzle index in 
      let c2 = Array.get puzzle next_index in

      (*cannot resolve, keep going*)
      if ((is_question_mark c1) && (is_question_mark c2)) then 
        aux (index + 1)

      (*both are resolved, check possibility *)
      else if ((not (is_question_mark c1)) && (not (is_question_mark c2))) then (
        if (not (Char.equal c1 c2)) then None
        else aux (index + 1)
      )
      
      (*only first is resolved, resolve second*)
      else if (is_question_mark c2) then (
        Array.set puzzle next_index c1;
        aux 0 
      )

      (*only second is resolved, resolve first*)
      else (
        Array.set puzzle index c2;
        aux 0
      )
  in

  aux 0 

let required_instructions barcode =
  
  let rec aux pattern_size = 
    match resolve barcode pattern_size with 
      | Some (solved) -> pattern_size
      | None -> aux (pattern_size + 1)
  in
  
  aux 1

let parse_barcodes input =
  Parsing.get_lines input

let solve barcodes =
  List.fold_left
    (fun res code -> res + required_instructions code)
    0
    barcodes

let part1 input =
  let barcodes = parse_barcodes input in
  solve barcodes

let part2 input =
  let barcodes = parse_barcodes input in
  let long_barcode = String.concat "" barcodes in
  required_instructions long_barcode