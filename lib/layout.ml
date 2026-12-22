(* Lines of text in reading order, and ruled tables, from a page's runs and
   rules. Text is converted here, per stretch of one font, so that the
   short i and reph reordering can cross run boundaries inside a word. *)

open Extract

type line = { ly : float; lx0 : float; ltext : string }

type table = {
  bbox : float * float * float * float;  (* x0, y0 (bottom), x1, y1 (top) *)
  cells : string array array;  (* rows top to bottom; merged cells are filled in their top-left cell *)
}

let collapse_spaces s =
  let b = Buffer.create (String.length s) in
  let prev_space = ref true in
  String.iter
    (fun c ->
      if c = ' ' then (if not !prev_space then Buffer.add_char b ' '; prev_space := true)
      else (Buffer.add_char b c; prev_space := c = '\t' || c = '\n'))
    s;
  let s = Buffer.contents b in
  String.trim s

(* A vertical rule crossing the gap between x0 and x1 at height y. *)
let rule_between rules y x0 x1 =
  List.exists
    (fun r ->
      Float.abs (r.rx0 -. r.rx1) < 1.5
      && r.rx0 > x0 -. 1. && r.rx0 < x1 +. 1.
      && Float.min r.ry0 r.ry1 <= y +. 1. && Float.max r.ry0 r.ry1 >= y -. 1.)
    rules

(* Legacy fonts draw matras, the reph and below-base ra as separate glyphs
   placed at their visual position, which is not their typing order. The
   content stream keeps typing order, so: group runs into lines by baseline
   keeping stream order, cut each line into chunks of glyphs that follow on
   from each other, and sort only the chunks by x. *)
let chunks_in_stream_order members =
  let chunks =
    List.fold_left
      (fun acc r ->
        match acc with
        | (p :: _ as chunk) :: rest
          when r.x0 >= p.x0 -. Float.max r.size 4. && r.x0 <= p.x1 +. (0.6 *. Float.max r.size 4.) ->
            (r :: chunk) :: rest
        | _ -> [ r ] :: acc)
      [] members
  in
  List.rev_map List.rev chunks
  |> List.stable_sort (fun a b -> compare (List.hd a).x0 (List.hd b).x0)
  |> List.concat

let lines_of_runs ~is_legacy ~rules runs =
  (* group into lines by baseline, in stream order *)
  let groups =
    List.fold_left
      (fun acc (r : run) ->
        let tol = 0.45 *. Float.max r.size 4. in
        let rec place = function
          | [] -> [ (r.y, [ r ]) ]
          | (y, members) :: rest when Float.abs (r.y -. y) <= tol -> (y, r :: members) :: rest
          | g :: rest -> g :: place rest
        in
        place acc)
      [] runs
    |> List.map (fun (y, members) -> (y, List.rev members))
    |> List.sort (fun (a, _) (b, _) -> compare b a)
  in
  List.map
    (fun (y, members) ->
      let members = chunks_in_stream_order members in
      (* drop duplicate runs (fake bold drawn twice with a small offset) *)
      let members =
        List.fold_left
          (fun acc r ->
            match acc with
            | p :: _ when p.text = r.text && Float.abs (p.x0 -. r.x0) < 1.5 -> acc
            | _ -> r :: acc)
          [] members
        |> List.rev
      in
      (* stretches of one font, separated by spaces or by a rule (tab) *)
      let buf = Buffer.create 64 in
      let seg = Buffer.create 64 in
      let seg_font = ref None in
      let flush () =
        (match !seg_font with
        | Some f ->
            let raw = Buffer.contents seg in
            Buffer.add_string buf (if is_legacy f then Kruti.convert ~curly_as_straight:(Legacy.curly_as_straight f.name) raw else raw)
        | None -> ());
        Buffer.clear seg;
        seg_font := None
      in
      let prev = ref None in
      List.iter
        (fun r ->
          let sep =
            match !prev with
            | None -> ""
            | Some p ->
                if rule_between rules y p.x1 r.x0 then "\t"
                else if r.x0 -. p.x1 > 0.2 *. Float.max r.size 1. then " "
                else ""
          in
          (match !seg_font with
          | Some f when f.key = r.font.key && sep <> "\t" -> Buffer.add_string seg sep
          | _ -> flush (); Buffer.add_string buf sep);
          (match !seg_font with None -> seg_font := Some r.font | Some _ -> ());
          Buffer.add_string seg r.text;
          prev := Some r)
        members;
      flush ();
      { ly = y; lx0 = (match members with r :: _ -> r.x0 | [] -> 0.); ltext = collapse_spaces (Buffer.contents buf) })
    groups
  |> List.filter (fun l -> l.ltext <> "")

(* ---------- tables ---------- *)

type seg = { horiz : bool; pos : float; lo : float; hi : float }

let segs_of_rules rules =
  List.filter_map
    (fun r ->
      let dx = Float.abs (r.rx1 -. r.rx0) and dy = Float.abs (r.ry1 -. r.ry0) in
      if dy < 1.5 && dx > 3. then Some { horiz = true; pos = (r.ry0 +. r.ry1) /. 2.; lo = Float.min r.rx0 r.rx1; hi = Float.max r.rx0 r.rx1 }
      else if dx < 1.5 && dy > 3. then Some { horiz = false; pos = (r.rx0 +. r.rx1) /. 2.; lo = Float.min r.ry0 r.ry1; hi = Float.max r.ry0 r.ry1 }
      else None)
    rules

(* Join collinear segments that touch or overlap. *)
let merge_segs segs =
  let sorted = List.sort (fun a b -> compare (a.pos, a.lo) (b.pos, b.lo)) segs in
  List.fold_left
    (fun acc s ->
      match acc with
      | p :: rest when Float.abs (p.pos -. s.pos) < 1.5 && s.lo <= p.hi +. 2. ->
          { p with hi = Float.max p.hi s.hi } :: rest
      | _ -> s :: acc)
    [] sorted

let touches h v =
  v.pos >= h.lo -. 2. && v.pos <= h.hi +. 2. && h.pos >= v.lo -. 2. && h.pos <= v.hi +. 2.

(* Cluster sorted values that lie within [tol] of each other. *)
let cluster tol values =
  let sorted = List.sort compare values in
  List.fold_left
    (fun acc v -> match acc with p :: _ when v -. p <= tol -> acc | _ -> v :: acc)
    [] sorted
  |> List.rev

let find_grids rules =
  let segs = segs_of_rules rules in
  let hs = Array.of_list (merge_segs (List.filter (fun s -> s.horiz) segs)) in
  let vs = Array.of_list (merge_segs (List.filter (fun s -> not s.horiz) segs)) in
  let nh = Array.length hs and nv = Array.length vs in
  (* union-find over h then v indices *)
  let parent = Array.init (nh + nv) Fun.id in
  let rec find i = if parent.(i) = i then i else (parent.(i) <- find parent.(i); parent.(i)) in
  let union a b = let a = find a and b = find b in if a <> b then parent.(a) <- b in
  Array.iteri (fun i h -> Array.iteri (fun j v -> if touches h v then union i (nh + j)) vs) hs;
  let comps = Hashtbl.create 8 in
  Array.iteri (fun i h -> Hashtbl.replace comps (find i) ((`H h) :: (try Hashtbl.find comps (find i) with Not_found -> []))) hs;
  Array.iteri (fun j v -> let k = find (nh + j) in Hashtbl.replace comps k ((`V v) :: (try Hashtbl.find comps k with Not_found -> []))) vs;
  Hashtbl.fold
    (fun _ members acc ->
      let hs = List.filter_map (function `H h -> Some h | _ -> None) members in
      let vs = List.filter_map (function `V v -> Some v | _ -> None) members in
      if List.length hs >= 2 && List.length vs >= 2 then (hs, vs) :: acc else acc)
    comps []

let table_of_grid ~is_legacy ~rules runs (hs, vs) =
  let xs = Array.of_list (cluster 2. (List.map (fun v -> v.pos) vs)) in
  let ys = Array.of_list (List.rev (cluster 2. (List.map (fun h -> h.pos) hs))) in  (* top first *)
  let ncols = Array.length xs - 1 and nrows = Array.length ys - 1 in
  if ncols < 1 || nrows < 1 then None
  else begin
    let v_at x y = List.exists (fun v -> Float.abs (v.pos -. x) < 2. && v.lo <= y +. 1. && v.hi >= y -. 1.) vs in
    let h_at y x = List.exists (fun h -> Float.abs (h.pos -. y) < 2. && h.lo <= x +. 1. && h.hi >= x -. 1.) hs in
    (* merged regions: union cells whose shared edge has no rule *)
    let id r c = (r * ncols) + c in
    let parent = Array.init (nrows * ncols) Fun.id in
    let rec find i = if parent.(i) = i then i else (parent.(i) <- find parent.(i); parent.(i)) in
    let union a b = let a = find a and b = find b in if a <> b then parent.(max a b) <- min a b in
    for r = 0 to nrows - 1 do
      for c = 0 to ncols - 1 do
        let ymid = (ys.(r) +. ys.(r + 1)) /. 2. and xmid = (xs.(c) +. xs.(c + 1)) /. 2. in
        if c + 1 < ncols && not (v_at xs.(c + 1) ymid) then union (id r c) (id r (c + 1));
        if r + 1 < nrows && not (h_at ys.(r + 1) xmid) then union (id r c) (id (r + 1) c)
      done
    done;
    let cell_of x y =
      let c = ref (-1) and r = ref (-1) in
      for i = 0 to ncols - 1 do if x >= xs.(i) && x < xs.(i + 1) then c := i done;
      for i = 0 to nrows - 1 do if y <= ys.(i) && y > ys.(i + 1) then r := i done;
      if !c < 0 || !r < 0 then None else Some (find (id !r !c))
    in
    let buckets = Hashtbl.create 64 in
    let outside = ref [] in
    List.iter
      (fun run ->
        let cx = (run.x0 +. run.x1) /. 2. and cy = run.y +. (0.3 *. run.size) in
        match cell_of cx cy with
        | Some k -> Hashtbl.replace buckets k (run :: (try Hashtbl.find buckets k with Not_found -> []))
        | None -> outside := run :: !outside)
      runs;
    let cells = Array.make_matrix nrows ncols "" in
    Hashtbl.iter
      (fun k members ->
        let text =
          lines_of_runs ~is_legacy ~rules (List.rev members)
          |> List.map (fun l -> l.ltext) |> String.concat " "
        in
        cells.(k / ncols).(k mod ncols) <- collapse_spaces (String.map (fun c -> if c = '\t' then ' ' else c) text))
      buckets;
    Some { bbox = (xs.(0), ys.(nrows), xs.(ncols), ys.(0)); cells }
  end

let tables ~is_legacy (page : page) =
  find_grids page.rules
  |> List.filter_map (table_of_grid ~is_legacy ~rules:page.rules page.runs)
  |> List.filter (fun t -> Array.exists (Array.exists (fun s -> s <> "")) t.cells)
  |> List.sort (fun a b -> let (_, _, _, ta) = a.bbox and (_, _, _, tb) = b.bbox in compare tb ta)
