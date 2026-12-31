open Graph

(* finding the augmented path for the graph : a path from
the source to the sink through which additional flow can be sent *)

let find_path graph idsource idtarget =
    let rec dfs_loop visited idsource =
        if idsource = idtarget then (Some [], visited)
        else
            let visited_node = idsource :: visited in (*on marque idsource comme visité*)
            let rec essaie arcs list_of_visited_node =
                match arcs with
                | [] -> (None, list_of_visited_node) (* plus aucun arc a essayer *)
                | arc :: res ->
                    if (arc.lbl > 0 && not (List.mem arc.tgt list_of_visited_node)) then
                        begin
                            match dfs_loop list_of_visited_node arc.tgt with (*on passe au voisin*)
                                | (Some chemin, visited_node_in_loop) -> (Some (arc :: chemin), visited_node_in_loop)
                                | (None, visited_node_in_loop) -> essaie res visited_node_in_loop (*pas de chemin trouvé : arc suivant*)
                        end
                    else essaie res list_of_visited_node (*arc saturé ou deja visité*)
            in
            essaie (out_arcs graph idsource) visited_node
    in
    fst (dfs_loop [] idsource) (*pour recuperer uniquement la liste d'arcs dans le tuple retourne par le dfs*)

let compute_bottleneck path = (* finds minimal capacity edge of a path *)
    let rec loop path bottleneck =
        match path with
        | [] -> bottleneck
        | arc::res ->
            if arc.lbl < bottleneck then
                loop res arc.lbl
            else
                loop res bottleneck
    in
    loop path max_int


let rec update_residual graph path bottleneck =
    match path with
    | [] -> graph
    | arc :: remaining_path ->
        (* Forward arc: remaining capacity decreases by the bottleneck *)
        let graph_after_forward =
            new_arc graph { arc with lbl = arc.lbl - bottleneck } in
        (* Backward arc: cancellable flow increases by the bottleneck *)
        begin
        match find_arc graph_after_forward arc.tgt arc.src with
        (* already exists: add the bottleneck to its label *)
        | Some reverse_arc ->
            update_residual
                (new_arc graph_after_forward { reverse_arc with lbl = reverse_arc.lbl + bottleneck })
                remaining_path bottleneck
        (* doesn't exist yet: create it with the bottleneck as label *)
        | None ->
            update_residual
                (new_arc graph_after_forward { src = arc.tgt; tgt = arc.src; lbl = bottleneck })
                remaining_path bottleneck
        end


let fordFulkerson graph idsource idsink =
    let rec loop graph totalflow =
        match find_path graph idsource idsink with
        | None | Some [] -> totalflow (* dfs returned an empty path: return totalflow *)
        | Some path -> (* dfs returned a non-empty path: update residual graph & add bottleneck value to totalflow*)
            let bottleneck = compute_bottleneck path in
            loop (update_residual graph path bottleneck) (totalflow + bottleneck)
    in
    loop graph 0
