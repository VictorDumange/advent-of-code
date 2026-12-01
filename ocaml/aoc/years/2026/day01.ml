open Tools

module IdOccurence = Map.Make (Int)

type id = {
  value : int;
  count : int;
}

module Id = struct
  type t = id

  let compare a b =
    Int.compare a.count b.count

end

let parse_ids input =
  let lines = Parsing.get_lines input in
  List.map int_of_string lines

let pairs counts_by_id =
  IdOccurence.fold 
    (fun id count res -> 
      {value = id ; count = count} :: res
    ) 
    counts_by_id 
    []

let occurences ids =
  let counts_by_id = List.fold_left
    (fun occ id -> 
      IdOccurence.add 
        id 
        (match (IdOccurence.find_opt id occ) with 
          | Some (nb) -> nb + 1
          | None -> 1
        )
        occ
      )
    IdOccurence.empty
    ids
  in
  pairs counts_by_id

let prioritize (ids : id list) (compare : id -> id -> int) = 
  List.sort compare ids

let top ids k = 
  
  let rec aux i iter acc =
    if i = k then acc
    else 
      aux (i+1) (List.tl iter) (List.hd iter :: acc)
  in

  aux 0 ids []

let multiply_ids (ids : id list) = 
  List.fold_left 
    (fun mul id -> id.value * mul) 
    1
    ids

let solve (ids : int list) (comparison : id -> id -> int) (k : int) =
  let top_k = fun sorted_ids -> top sorted_ids k in
  let sort = fun (ids : id list) -> (prioritize ids comparison) in
  ids 
    |> occurences
    |> sort
    |> top_k
    |> multiply_ids

let greater_than = 
  fun ida idb -> Id.compare idb ida

let smaller_than = 
  Id.compare

let part1 input k = 
  let ids = parse_ids input in
  solve ids greater_than k

let part2 input k =
  let ids = parse_ids input in
  solve ids smaller_than k