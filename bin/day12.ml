open! Lib

(* 1. Partition the grid.
   2. Traverse each garden plot, moving only in vertical axis and horizontal axis. *)

(* Partition rowwise and columnwise seperately, one after another. *)
type dir = Grid.dir

module SDir = Set.Make (struct
  type t = dir

  let compare a b =
    let open Grid in
    match (a, b) with
    | Up, Right -> 1
    | Up, Down -> 2
    | Up, Left -> 3
    | Right, Down -> 1
    | Right, Left -> 2
    | Down, Left -> 1
    | Right, Up -> -1
    | Down, Up -> -2
    | Left, Up -> -3
    | Down, Right -> -1
    | Left, Right -> -2
    | Left, Down -> -1
    | _ -> 0
end)

let all_dirs = SDir.of_list Grid.[ Up; Down; Left; Right ]

type fence = dir list

type plot = {
  loc : Grid.loc;
  fence : fence;
  plant : char;
}

let fence_row_pair (lss : plot list list) =
  let pair_ls = List.combine (List.hd lss) (List.nth lss 1) in
  (* Lowest row index is 'at the bottom'. *)
  pair_ls
  |> List.map (fun (below, above) ->
         if below.plant == above.plant then (below, above)
         else
           Grid.
             ( { below with fence = Up :: below.fence },
               { above with fence = Down :: above.fence } ))
  |> List.split

let fence_column_pair (lss : plot list list) =
  assert (List.length (List.hd lss) == 2);
  lss
  |> List.map Pair.head_pair_of_list
  |> List.map (fun (left, right) ->
         if left.plant == right.plant then (left, right)
         else
           Grid.
             ( { left with fence = Right :: left.fence },
               { right with fence = Left :: right.fence } ))

let fence_row idx (lss : plot list list) =
  (* i == 0 is bottom row *)
  let fence_below idx lss =
    let bottom_edge_rows =
      lss
      |> List.filteri (fun i _ -> i == idx - 1 || i == idx)
      |> fence_row_pair
    in
    (* Merge the line of fencing back in to the grid. *)
    lss
    |> List.mapi (fun i row ->
           if i == idx - 1 then fst bottom_edge_rows
           else if i == idx then snd bottom_edge_rows
           else row)
  in
  (* Fence below and above the row to be fenced. *)
  let lss' = fence_below idx lss in
  let lss'' = fence_below (idx + 1) lss' in
  lss''

let fence_column idx (lss : plot list list) =
  let fence_left idx lss =
    let left_edge_colums =
      lss
      |> List.map (fun row ->
             List.filteri (fun i _row_el -> i == idx - 1 || i == idx) row)
      |> fence_column_pair
    in
    (* Merge the fenced colum pair back into the grid. *)
    lss
    |> List.mapi (fun row_i row ->
           row
           |> List.mapi (fun col_i el ->
                  if col_i == idx - 1 then
                    List.nth left_edge_colums row_i |> fst
                  else if col_i == idx then
                    List.nth left_edge_colums row_i |> snd
                  else el))
  in
  (* Fence left and rigth of the column to be fenced. *)
  let lss' = fence_left idx lss in
  let lss'' = fence_left (idx + 1) lss' in
  lss''

let pad_grid pad_el lss =
  let width, _height = Grid.size lss in
  let lss_rows_padded =
    lss |> List.map (fun row -> pad_el :: (row @ [ pad_el ]))
  in
  let pad_row = List.init (width + 2) (fun _ -> pad_el) in
  pad_row :: (lss_rows_padded @ [ pad_row ])

let remove_hd_and_tl ls =
  List.filteri (fun i _ -> i > 0 && i < List.length ls - 1) ls

let remove_pad lss = lss |> remove_hd_and_tl |> List.map remove_hd_and_tl

let fence_grid (lss : char list list) =
  let width, height = Grid.size lss in
  let lss =
    lss |> pad_grid '.'
    |> Grid.mapi (fun (x, y) plant -> { plant; loc = (x, y); fence = [] })
  in

  (* Fence at each 0 < idx <= n *)
  let rec aux fencer n lss =
    if n == 0 then lss
    else
      let lss' = fencer n lss in
      aux fencer (n - 1) lss'
  in
  aux fence_row height lss |> aux fence_column width |> remove_pad
  |> Grid.mapi (fun _ plot ->
         let x, y = plot.loc in
         {
           plant = plot.plant;
           loc = (x - 1, y - 1);
           fence = SDir.of_list plot.fence |> SDir.to_list;
         })

let parse () =
  let lns = Parsing.Text.seq_of_lns "./puzzles/day12.txt" in
  let chars =
    List.of_seq lns |> List.map @@ fun ln -> String.to_seq ln |> List.of_seq
  in
  fence_grid chars |> List.rev
  |> Grid.mapi (fun _loc plot ->
         { plot with fence = SDir.of_list plot.fence |> SDir.to_list })

type plotted = {
  plot : plot;
  label : int;
}

let fences_compl plot =
  let fences = SDir.of_list plot.fence in
  SDir.diff all_dirs fences |> SDir.to_list

let visited (vis : plotted list) loc =
  vis |> List.exists (fun v -> Grid.eq v.plot.loc loc)

let unvisited lss (vis : plotted list) =
  lss
  |> Grid.fold
       (fun acc plot -> if visited vis plot.loc then acc else plot :: acc)
       []

let adjacent_same_label lss vis plot =
  fences_compl plot
  |> List.filter_map (fun dir ->
         let new_loc = Grid.move plot.loc dir in
         let on_grid = Grid.on_grid (Grid.size lss) new_loc in
         let unvisited = Bool.not (visited vis new_loc) in
         if on_grid && unvisited then Some (Grid.at lss new_loc) else None)

let plot (fenced : plot list list) : plotted list =
  let rec aux vis same_label label lss cur =
    let vis = { plot = cur; label } :: vis in
    (* find any adjacent plots in the same region *)
    match cur |> adjacent_same_label lss vis with
    | hd :: tl -> aux vis (same_label @ tl) label lss hd
    | [] -> (
        (* no more adjacent plots belonging in this region *)
        match
          List.filter (fun plot -> Bool.not (visited vis plot.loc)) same_label
        with
        (* pick up other paths to plots in the same region *)
        | hd :: tl -> aux vis tl label lss hd
        | [] -> (
            (* region fully explored, incr the region label and find an un-visited starting point *)
            match unvisited lss vis with
            | an_unvisited :: _tl -> aux vis [] (label + 1) lss an_unvisited
            | [] -> vis))
  in
  aux [] [] 0 fenced (Grid.at fenced (0, 0))

let area = List.length

let perim =
  List.fold_left (fun acc plotted -> List.length plotted.plot.fence + acc) 0

let with_fences (plots : plot list) =
  List.filter (fun plot -> List.length plot.fence > 0) plots

let remove_dir dirs (dir : dir) =
  let dirs' = List.filter (fun d -> Bool.not (d == dir)) dirs in
  assert (List.length dirs' + 1 == List.length dirs);
  dirs'

let remove_fence plots dir cur =
  List.map
    (fun plot ->
      if plot.loc = cur.loc then
        let fence' = remove_dir plot.fence dir in
        { plot with fence = fence' }
      else plot)
    plots

let fence_adj plots dir (cur : plot) =
  let open Grid in
  let cand_locs =
    match dir with
    | Up | Down -> [ move cur.loc Left; move cur.loc Right ]
    | Left | Right -> [ move cur.loc Up; move cur.loc Down ]
  in
  cand_locs
  (* candidate loc is part of this region (and has at lease one fence due to earlier filtering) *)
  |> List.filter (fun loc ->
         List.exists
           (fun plot ->
             eq plot.loc loc
             && (* candidate loc has a fence on the side of interest *)
             List.exists (fun fence -> fence == dir) plot.fence)
           plots)
  (* map a loc into the associated plot *)
  |> List.map (fun loc ->
         List.filter (fun plot -> eq plot.loc loc) plots |> List.hd)

let rec remove_fences (plots : plot list) dir cur =
  (* remove (only) the correct fence from cur *)
  let plots = remove_fence plots dir cur in
  (* find 'fence-adjacent' plots, with fences that are part of this side *)
  let adj = fence_adj plots dir cur in
  (* remove_fences, recursively for the fence-adjacent plots *)
  let plots =
    List.fold_left
      (fun plots adj_plot -> remove_fences plots dir adj_plot)
      plots adj
  in
  plots

let sides (region : plotted list) =
  let plots = List.map (fun plotted -> plotted.plot) region in
  let rec aux sides plots =
    (* filter ls for plots with at least one fence *)
    match with_fences plots with
    | [] -> sides
    | cur :: _tl ->
        (* pick a fence which is a new side *)
        let dir = List.hd cur.fence in
        (* recursively remove all fences that are part of this new side *)
        let plots' = remove_fences plots dir cur in
        aux (sides + 1) plots'
  in
  aux 0 plots

let regions =
  List.fold_left
    (fun acc plotted ->
      let label = plotted.label in
      match List.assoc_opt label acc with
      | Some region_ls ->
          (label, plotted :: region_ls) :: List.remove_assoc label acc
      | None -> (label, [ plotted ]) :: acc)
    []

let sum_region (_label, region) = area region * perim region

(* Use sides rather than perim for part 2. *)
let sum_region_2 (_label, region) = area region * sides region

let () =
  let fenced = parse () in
  let plotted_ls = plot fenced in
  let regions = regions plotted_ls in
  regions |> List.map sum_region |> List.fold_left ( + ) 0
  |> Printf.printf "part 1: %i\n";
  regions |> List.map sum_region_2 |> List.fold_left ( + ) 0
  |> Printf.printf "part 2: %i\n"
