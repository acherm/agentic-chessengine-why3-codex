module E = Engine_extracted

let send line =
  print_endline line;
  flush stdout

let is_digit c = c >= '0' && c <= '9'

let split_ws s =
  let n = String.length s in
  let rec skip i =
    if i < n && (s.[i] = ' ' || s.[i] = '\t') then skip (i + 1) else i
  in
  let rec take i j =
    if j < n && s.[j] <> ' ' && s.[j] <> '\t' then take i (j + 1)
    else (String.sub s i (j - i), j)
  in
  let rec loop i acc =
    let i = skip i in
    if i >= n then List.rev acc
    else
      let tok, j = take i i in
      loop j (tok :: acc)
  in
  loop 0 []

let z_of_int = Z.of_int
let int_of_z = Z.to_int

let file_of_char c = Char.code c - Char.code 'a'
let rank_of_char c = Char.code c - Char.code '1'

let sq_of_file_rank file rank = z_of_int ((rank * 8) + file)

let sq_of_uci s idx =
  let file = file_of_char s.[idx] in
  let rank = rank_of_char s.[idx + 1] in
  sq_of_file_rank file rank

let uci_of_sq sq =
  let i = int_of_z sq in
  let file = i mod 8 in
  let rank = i / 8 in
  let fc = Char.chr (Char.code 'a' + file) in
  let rc = Char.chr (Char.code '1' + rank) in
  String.init 2 (fun k -> if k = 0 then fc else rc)

let promo_kind c =
  match c with
  | 'q' | 'Q' -> E.Queen
  | 'r' | 'R' -> E.Rook
  | 'b' | 'B' -> E.Bishop
  | 'n' | 'N' -> E.Knight
  | _ -> E.Queen

let same_color c1 c2 =
  match c1, c2 with
  | E.White, E.White -> true
  | E.Black, E.Black -> true
  | _ -> false

let other_color = E.other_color

let idx_of_file_rank file rank = (rank * 8) + file
let file_rank_of_idx idx = (idx mod 8, idx / 8)

let mirror_idx idx =
  let f, r = file_rank_of_idx idx in
  ((7 - r) * 8) + f

let cell_at pos file rank =
  if file < 0 || file >= 8 || rank < 0 || rank >= 8 then None
  else Some pos.E.board.(idx_of_file_rank file rank)

let piece_at pos file rank color kind =
  match cell_at pos file rank with
  | Some (E.Occupied (c, k)) -> same_color c color && k = kind
  | _ -> false

let is_attacked_by pos target_idx attacker =
  let tf, tr = file_rank_of_idx target_idx in

  let pawn_attacks =
    match attacker with
    | E.White ->
        piece_at pos (tf - 1) (tr - 1) E.White E.Pawn
        || piece_at pos (tf + 1) (tr - 1) E.White E.Pawn
    | E.Black ->
        piece_at pos (tf - 1) (tr + 1) E.Black E.Pawn
        || piece_at pos (tf + 1) (tr + 1) E.Black E.Pawn
  in

  let knight_offsets =
    [|
      (1, 2); (2, 1); (2, -1); (1, -2); (-1, -2); (-2, -1); (-2, 1); (-1, 2);
    |]
  in
  let knight_attacks =
    Array.exists
      (fun (df, dr) -> piece_at pos (tf + df) (tr + dr) attacker E.Knight)
      knight_offsets
  in

  let king_offsets =
    [| (-1, -1); (0, -1); (1, -1); (-1, 0); (1, 0); (-1, 1); (0, 1); (1, 1) |]
  in
  let king_attacks =
    Array.exists
      (fun (df, dr) -> piece_at pos (tf + df) (tr + dr) attacker E.King)
      king_offsets
  in

  let rec ray_hits file rank df dr bishop_like rook_like =
    let nf = file + df in
    let nr = rank + dr in
    match cell_at pos nf nr with
    | None -> false
    | Some E.Empty -> ray_hits nf nr df dr bishop_like rook_like
    | Some (E.Occupied (c, k)) ->
        if not (same_color c attacker) then false
        else
          match k with
          | E.Queen -> true
          | E.Bishop -> bishop_like
          | E.Rook -> rook_like
          | _ -> false
  in

  pawn_attacks
  || knight_attacks
  || king_attacks
  || ray_hits tf tr 1 1 true false
  || ray_hits tf tr 1 (-1) true false
  || ray_hits tf tr (-1) 1 true false
  || ray_hits tf tr (-1) (-1) true false
  || ray_hits tf tr 1 0 false true
  || ray_hits tf tr (-1) 0 false true
  || ray_hits tf tr 0 1 false true
  || ray_hits tf tr 0 (-1) false true

let find_king pos side =
  let rec loop i =
    if i >= Array.length pos.E.board then None
    else
      match pos.E.board.(i) with
      | E.Occupied (c, E.King) when same_color c side -> Some i
      | _ -> loop (i + 1)
  in
  loop 0

let in_check pos side =
  match find_king pos side with
  | None -> true
  | Some king_idx -> is_attacked_by pos king_idx (other_color side)

let same_move a b =
  Z.equal a.E.from_sq b.E.from_sq
  && Z.equal a.E.to_sq b.E.to_sq
  && Z.equal a.E.promo b.E.promo

let move_is_legal pos m =
  let captured = E.make_move pos m in
  let mover = other_color pos.E.turn in
  let legal = not (in_check pos mover) in
  E.unmake_move pos m captured;
  legal

let equal_move m from_sq to_sq promo =
  Z.equal m.E.from_sq from_sq
  && Z.equal m.E.to_sq to_sq
  && ((not promo) || Z.equal m.E.promo Z.one)

let parse_uci_move s =
  let len = String.length s in
  if len < 4 then None
  else
    let from_sq = sq_of_uci s 0 in
    let to_sq = sq_of_uci s 2 in
    let promo = len >= 5 in
    let promo_char = if promo then Some s.[4] else None in
    Some (from_sq, to_sq, promo, promo_char)

let apply_fallback_move pos (from_sq, to_sq, promo, promo_char) =
  let from_i = int_of_z from_sq in
  let to_i = int_of_z to_sq in
  let moving = pos.E.board.(from_i) in
  let to_before = pos.E.board.(to_i) in

  let from_file = from_i mod 8 in
  let to_file = to_i mod 8 in
  let is_diag = abs (to_file - from_file) = 1 in

  pos.E.board.(from_i) <- E.Empty;

  (match moving with
  | E.Occupied (c, E.Pawn) when is_diag && to_before = E.Empty ->
      let cap_idx = if c = E.White then to_i - 8 else to_i + 8 in
      if cap_idx >= 0 && cap_idx < Array.length pos.E.board then
        pos.E.board.(cap_idx) <- E.Empty
  | _ -> ());

  let moved_piece =
    match moving, promo, promo_char with
    | E.Occupied (c, E.Pawn), true, Some pc -> E.Occupied (c, promo_kind pc)
    | E.Occupied (c, E.Pawn), true, None -> E.Occupied (c, E.Queen)
    | _ -> moving
  in
  pos.E.board.(to_i) <- moved_piece;

  (match moving, from_i, to_i with
  | E.Occupied (_, E.King), 4, 6 ->
      pos.E.board.(5) <- pos.E.board.(7);
      pos.E.board.(7) <- E.Empty
  | E.Occupied (_, E.King), 4, 2 ->
      pos.E.board.(3) <- pos.E.board.(0);
      pos.E.board.(0) <- E.Empty
  | E.Occupied (_, E.King), 60, 62 ->
      pos.E.board.(61) <- pos.E.board.(63);
      pos.E.board.(63) <- E.Empty
  | E.Occupied (_, E.King), 60, 58 ->
      pos.E.board.(59) <- pos.E.board.(56);
      pos.E.board.(56) <- E.Empty
  | _ -> ());

  pos.E.turn <- other_color pos.E.turn

let apply_uci_move pos s =
  match parse_uci_move s with
  | None -> ()
  | Some parsed ->
      let from_sq, to_sq, promo, _ = parsed in
      let mb = E.generate_moves pos in
      let rec find i =
        if Z.geq i mb.E.count then None
        else
          let m = mb.E.moves.(int_of_z i) in
          if equal_move m from_sq to_sq promo then Some m else find (Z.succ i)
      in
      (match find Z.zero with
      | Some m ->
          ignore (E.make_move pos m)
      | None ->
          apply_fallback_move pos parsed)

let position_from_start () = E.start_position ()

let position_from_fen board_part side_part =
  let pos = E.start_position () in
  Array.fill pos.E.board 0 (Array.length pos.E.board) E.Empty;

  let rank = ref 7 in
  let file = ref 0 in

  String.iter
    (fun ch ->
      if ch = '/' then (
        decr rank;
        file := 0)
      else if is_digit ch then
        file := !file + (Char.code ch - Char.code '0')
      else
        let color = if ch >= 'A' && ch <= 'Z' then E.White else E.Black in
        let piece =
          match Char.lowercase_ascii ch with
          | 'p' -> E.Pawn
          | 'n' -> E.Knight
          | 'b' -> E.Bishop
          | 'r' -> E.Rook
          | 'q' -> E.Queen
          | 'k' -> E.King
          | _ -> E.Pawn
        in
        if !file >= 0 && !file < 8 && !rank >= 0 && !rank < 8 then
          pos.E.board.((!rank * 8) + !file) <- E.Occupied (color, piece);
        incr file)
    board_part;

  pos.E.turn <- if side_part = "b" then E.Black else E.White;
  pos

let parse_position tokens =
  match tokens with
  | "position" :: "startpos" :: rest ->
      let pos = position_from_start () in
      let moves =
        match rest with
        | "moves" :: ms -> ms
        | _ -> []
      in
      List.iter (apply_uci_move pos) moves;
      pos
  | "position" :: "fen" :: board :: side :: _castling :: _ep :: _halfmove
    :: _fullmove :: rest ->
      let pos = position_from_fen board side in
      let moves =
        match rest with
        | "moves" :: ms -> ms
        | _ -> []
      in
      List.iter (apply_uci_move pos) moves;
      pos
  | _ -> position_from_start ()

let piece_value = function
  | E.Pawn -> 100
  | E.Knight -> 320
  | E.Bishop -> 330
  | E.Rook -> 500
  | E.Queen -> 900
  | E.King -> 0

let pawn_pst =
  [|
    0; 0; 0; 0; 0; 0; 0; 0;
    50; 50; 50; 50; 50; 50; 50; 50;
    10; 10; 20; 30; 30; 20; 10; 10;
    5; 5; 10; 25; 25; 10; 5; 5;
    0; 0; 0; 20; 20; 0; 0; 0;
    5; -5; -10; 0; 0; -10; -5; 5;
    5; 10; 10; -20; -20; 10; 10; 5;
    0; 0; 0; 0; 0; 0; 0; 0;
  |]

let knight_pst =
  [|
    -50; -40; -30; -30; -30; -30; -40; -50;
    -40; -20; 0; 5; 5; 0; -20; -40;
    -30; 5; 10; 15; 15; 10; 5; -30;
    -30; 0; 15; 20; 20; 15; 0; -30;
    -30; 5; 15; 20; 20; 15; 5; -30;
    -30; 0; 10; 15; 15; 10; 0; -30;
    -40; -20; 0; 0; 0; 0; -20; -40;
    -50; -40; -30; -30; -30; -30; -40; -50;
  |]

let bishop_pst =
  [|
    -20; -10; -10; -10; -10; -10; -10; -20;
    -10; 5; 0; 0; 0; 0; 5; -10;
    -10; 10; 10; 10; 10; 10; 10; -10;
    -10; 0; 10; 10; 10; 10; 0; -10;
    -10; 5; 5; 10; 10; 5; 5; -10;
    -10; 0; 5; 10; 10; 5; 0; -10;
    -10; 0; 0; 0; 0; 0; 0; -10;
    -20; -10; -10; -10; -10; -10; -10; -20;
  |]

let rook_pst =
  [|
    0; 0; 0; 5; 5; 0; 0; 0;
    -5; 0; 0; 0; 0; 0; 0; -5;
    -5; 0; 0; 0; 0; 0; 0; -5;
    -5; 0; 0; 0; 0; 0; 0; -5;
    -5; 0; 0; 0; 0; 0; 0; -5;
    -5; 0; 0; 0; 0; 0; 0; -5;
    5; 10; 10; 10; 10; 10; 10; 5;
    0; 0; 0; 0; 0; 0; 0; 0;
  |]

let queen_pst =
  [|
    -20; -10; -10; -5; -5; -10; -10; -20;
    -10; 0; 0; 0; 0; 0; 0; -10;
    -10; 0; 5; 5; 5; 5; 0; -10;
    -5; 0; 5; 5; 5; 5; 0; -5;
    0; 0; 5; 5; 5; 5; 0; -5;
    -10; 5; 5; 5; 5; 5; 0; -10;
    -10; 0; 5; 0; 0; 0; 0; -10;
    -20; -10; -10; -5; -5; -10; -10; -20;
  |]

let king_pst =
  [|
    -30; -40; -40; -50; -50; -40; -40; -30;
    -30; -40; -40; -50; -50; -40; -40; -30;
    -30; -40; -40; -50; -50; -40; -40; -30;
    -30; -40; -40; -50; -50; -40; -40; -30;
    -20; -30; -30; -40; -40; -30; -30; -20;
    -10; -20; -20; -20; -20; -20; -20; -10;
    20; 20; 0; 0; 0; 0; 20; 20;
    20; 30; 10; 0; 0; 10; 30; 20;
  |]

let pst_bonus kind color idx =
  let i = if color = E.White then idx else mirror_idx idx in
  match kind with
  | E.Pawn -> pawn_pst.(i)
  | E.Knight -> knight_pst.(i)
  | E.Bishop -> bishop_pst.(i)
  | E.Rook -> rook_pst.(i)
  | E.Queen -> queen_pst.(i)
  | E.King -> king_pst.(i)

let evaluate pos =
  let score = ref 0 in
  for i = 0 to 63 do
    match pos.E.board.(i) with
    | E.Empty -> ()
    | E.Occupied (c, k) ->
        let v = piece_value k + pst_bonus k c i in
        if same_color c pos.E.turn then score := !score + v else score := !score - v
  done;
  !score

let is_capture pos m =
  match pos.E.board.(int_of_z m.E.to_sq) with
  | E.Empty -> false
  | E.Occupied _ -> true

let is_promo m = Z.equal m.E.promo Z.one

let move_score pos m =
  let promo_bonus = if is_promo m then 7000 else 0 in
  let capture_bonus =
    match pos.E.board.(int_of_z m.E.to_sq), pos.E.board.(int_of_z m.E.from_sq) with
    | E.Occupied (_, victim), E.Occupied (_, mover) ->
        10000 + (piece_value victim * 10) - piece_value mover
    | _ -> 0
  in
  promo_bonus + capture_bonus

let order_moves pos moves =
  List.sort
    (fun a b -> compare (move_score pos b) (move_score pos a))
    moves

let legal_moves pos =
  let mb = E.generate_moves pos in
  let rec collect i acc =
    if Z.geq i mb.E.count then acc
    else
      let m = mb.E.moves.(int_of_z i) in
      let acc' = if move_is_legal pos m then m :: acc else acc in
      collect (Z.succ i) acc'
  in
  collect Z.zero []

let legal_capture_moves pos =
  List.filter (fun m -> is_capture pos m || is_promo m) (legal_moves pos)

let inf = 1_000_000_000
let mate = 100_000_000

exception Search_timeout

type search_ctx = {
  deadline: float option;
  mutable nodes: int;
}

let should_stop ctx =
  ctx.nodes <- ctx.nodes + 1;
  if (ctx.nodes land 2047) = 0 then
    match ctx.deadline with
    | Some t when Unix.gettimeofday () >= t -> raise Search_timeout
    | _ -> ()

let rec quiescence ctx pos alpha beta qdepth ply =
  should_stop ctx;
  let stand = evaluate pos in
  if qdepth <= 0 then stand
  else if stand >= beta then beta
  else
    let a = ref (max alpha stand) in
    let caps = order_moves pos (legal_capture_moves pos) in
    let rec loop = function
      | [] -> !a
      | m :: tl ->
          let captured = E.make_move pos m in
          let score = - (quiescence ctx pos (-beta) (- !a) (qdepth - 1) (ply + 1)) in
          E.unmake_move pos m captured;
          if score >= beta then beta
          else (
            if score > !a then a := score;
            loop tl)
    in
    loop caps

let rec negamax ctx pos depth alpha beta ply =
  should_stop ctx;
  if depth <= 0 then quiescence ctx pos alpha beta 4 ply
  else
    let moves = order_moves pos (legal_moves pos) in
    match moves with
    | [] -> if in_check pos pos.E.turn then -mate + ply else 0
    | _ ->
        let a = ref alpha in
        let best = ref (-inf) in
        let rec loop = function
          | [] -> !best
          | m :: tl ->
              let captured = E.make_move pos m in
              let score = - (negamax ctx pos (depth - 1) (-beta) (- !a) (ply + 1)) in
              E.unmake_move pos m captured;
              if score > !best then best := score;
              if score > !a then a := score;
              if !a >= beta then !best else loop tl
        in
        loop moves

let search_root ctx pos depth prev_best =
  let moves = legal_moves pos in
  match moves with
  | [] -> (E.null_move, if in_check pos pos.E.turn then -mate else 0)
  | _ ->
      let ordered =
        let base = order_moves pos moves in
        match prev_best with
        | None -> base
        | Some bm ->
            if List.exists (fun m -> same_move m bm) base then
              bm :: List.filter (fun m -> not (same_move m bm)) base
            else base
      in
      let best_move = ref (List.hd ordered) in
      let best_score = ref (-inf) in
      let alpha = ref (-inf) in
      List.iter
        (fun m ->
          let captured = E.make_move pos m in
          let score = - (negamax ctx pos (depth - 1) (-inf) (- !alpha) 1) in
          E.unmake_move pos m captured;
          if score > !best_score then (
            best_score := score;
            best_move := m);
          if score > !alpha then alpha := score)
        ordered;
      (!best_move, !best_score)

type go_params = {
  depth: int option;
  movetime: int option;
  wtime: int option;
  btime: int option;
  winc: int;
  binc: int;
  movestogo: int option;
  infinite: bool;
}

let default_go_params =
  {
    depth = None;
    movetime = None;
    wtime = None;
    btime = None;
    winc = 0;
    binc = 0;
    movestogo = None;
    infinite = false;
  }

let int_of_string_opt s = try Some (int_of_string s) with _ -> None

let parse_go tokens =
  let rec loop p = function
    | [] -> p
    | "depth" :: v :: tl ->
        loop { p with depth = int_of_string_opt v } tl
    | "movetime" :: v :: tl ->
        loop { p with movetime = int_of_string_opt v } tl
    | "wtime" :: v :: tl ->
        loop { p with wtime = int_of_string_opt v } tl
    | "btime" :: v :: tl ->
        loop { p with btime = int_of_string_opt v } tl
    | "winc" :: v :: tl ->
        loop { p with winc = (match int_of_string_opt v with Some x -> x | None -> p.winc) } tl
    | "binc" :: v :: tl ->
        loop { p with binc = (match int_of_string_opt v with Some x -> x | None -> p.binc) } tl
    | "movestogo" :: v :: tl ->
        loop { p with movestogo = int_of_string_opt v } tl
    | "infinite" :: tl ->
        loop { p with infinite = true } tl
    | _ :: tl -> loop p tl
  in
  loop default_go_params tokens

let compute_deadline side p =
  if p.infinite then None
  else
    match p.movetime with
    | Some ms -> Some (Unix.gettimeofday () +. (float_of_int (max 10 (ms - 5)) /. 1000.0))
    | None ->
        let tleft, inc =
          match side with
          | E.White -> (p.wtime, p.winc)
          | E.Black -> (p.btime, p.binc)
        in
        (match tleft with
        | None -> None
        | Some t ->
            let moves = match p.movestogo with Some m when m > 0 -> m | _ -> 24 in
            let base = (t / (moves + 2)) + (inc / 2) in
            let alloc = max 15 (min (t - 20) base) in
            Some (Unix.gettimeofday () +. (float_of_int alloc /. 1000.0)))

let select_move pos p default_depth =
  let max_depth = match p.depth with Some d -> max 1 d | None -> default_depth in
  let deadline = compute_deadline pos.E.turn p in
  let ctx = { deadline; nodes = 0 } in
  let best = ref None in
  let score = ref (-inf) in
  let depth_reached = ref 0 in
  let d = ref 1 in
  (try
     while !d <= max_depth do
       let m, s = search_root ctx pos !d !best in
       best := Some m;
       score := s;
       depth_reached := !d;
       d := !d + 1
     done
   with Search_timeout -> ());
  let chosen =
    match !best with
    | Some m -> m
    | None ->
        (match legal_moves pos with
        | m :: _ -> m
        | [] -> E.null_move)
  in
  (chosen, !score, !depth_reached, ctx.nodes)

let uci_of_move m =
  if
    Z.equal m.E.from_sq Z.zero
    && Z.equal m.E.to_sq Z.zero
    && Z.equal m.E.promo Z.zero
  then "0000"
  else
    let base = uci_of_sq m.E.from_sq ^ uci_of_sq m.E.to_sq in
    if Z.equal m.E.promo Z.one then base ^ "q" else base

let () =
  let current_pos = ref (position_from_start ()) in
  let default_depth = ref 6 in

  let rec loop () =
    match input_line stdin with
    | exception End_of_file -> ()
    | line ->
        let tokens = split_ws line in
        (match tokens with
        | [] -> ()
        | "uci" :: _ ->
            send "id name WhyML Engine (iterative)";
            send "id author Mathieu+Codex";
            send "uciok"
        | "isready" :: _ -> send "readyok"
        | "ucinewgame" :: _ -> current_pos := position_from_start ()
        | "setoption" :: "name" :: "Depth" :: "value" :: v :: _ ->
            (match int_of_string_opt v with
            | Some d when d > 0 -> default_depth := d
            | _ -> ())
        | "setoption" :: _ -> ()
        | "position" :: _ -> current_pos := parse_position tokens
        | "go" :: rest ->
            let params = parse_go rest in
            let m, s, d, n = select_move !current_pos params !default_depth in
            let uci_move = uci_of_move m in
            send (Printf.sprintf "info depth %d score cp %d nodes %d" d s n);
            send ("bestmove " ^ uci_move);
            if uci_move <> "0000" then apply_uci_move !current_pos uci_move
        | "stop" :: _ -> ()
        | "quit" :: _ -> exit 0
        | "debug" :: _ -> ()
        | _ -> ());
        loop ()
  in
  loop ()
