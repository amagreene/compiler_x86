open Printf
module NeighborSet = Set.Make (String)

type neighborst = NeighborSet.t

module Graph = Map.Make (String)

type grapht = neighborst Graph.t

module StringSet = Set.Make (String)

type livet = StringSet.t

let empty : grapht = Graph.empty

let add_node (g : grapht) (name : string) : grapht =
  if Graph.mem name g then
    g
  else
    Graph.add name NeighborSet.empty g
;;

let add_directed_edge (g : grapht) (n1 : string) (n2 : string) : grapht =
  let g' = add_node (add_node g n1) n2 in
  let curr_neighbors = Graph.find n1 g' in
  Graph.add n1 (NeighborSet.add n2 curr_neighbors) g'
;;

let add_edge (g : grapht) (n1 : string) (n2 : string) : grapht =
  let g' = add_directed_edge g n1 n2 in
  add_directed_edge g' n2 n1
;;

let rec add_edges (graph : grapht) (key : string) (new_edges : string list) : grapht =
  match new_edges with
  | [] -> graph
  | x :: xs ->
      let new_graph = add_edge graph key x in
      add_edges new_graph key xs
;;



let remove_node (g: grapht) (n : string) : grapht = 
  if Graph.mem n g then 
    let g' = Graph.remove n g in 
    Graph.mapi (fun _ neighbors -> NeighborSet.remove n neighbors) g'
  else
    failwith "Something went wrong"

let get_neighbors (g : grapht) (name : string) : string list =
  if Graph.mem name g then
    NeighborSet.fold (fun n ns -> n :: ns) (Graph.find name g) []
  else
    []
;;

let get_vertices (g : grapht) : string list =
  let keys, _ = List.split (Graph.bindings g) in
  keys
;;

let string_of_graph (g : grapht) : string =
  let string_of_neighbors (n : string) : string = ExtString.String.join ", " (get_neighbors g n) in
  ExtString.String.join "\n"
    (List.map (fun k -> sprintf "%s: %s" k (string_of_neighbors k)) (get_vertices g))
;;

let rec make_interconnected_graph (graph : grapht) (nodes : StringSet.t) : grapht = 
  (* Printf.printf "printing nodes: ";  *)
  (* (StringSet.iter print_endline nodes); *)
  let node_list = StringSet.elements nodes in 
  match node_list with 
  | [] -> 
    (* Printf.printf "Interconnected graph: %s\n" (string_of_graph graph); *)
    graph
  | x :: xs -> 
    let rest_nodes = StringSet.remove x nodes in 
    let graph_with_node = add_node graph x in 
    let new_graph = add_edges graph_with_node x (StringSet.elements rest_nodes) in
    (* Printf.printf "new graph before recursion: %s\n" (string_of_graph new_graph); *)
    make_interconnected_graph new_graph (StringSet.of_list xs) 
