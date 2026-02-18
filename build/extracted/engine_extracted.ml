type color =
  | White
  | Black

type piece_kind =
  | Pawn
  | Knight
  | Bishop
  | Rook
  | Queen
  | King

type cell =
  | Empty
  | Occupied of color * piece_kind

type move = {
  from_sq: Z.t;
  to_sq: Z.t;
  promo: Z.t;
  }

type position = {
  board: cell array;
  mutable turn: color;
  }

type move_buffer = {
  mutable count: Z.t;
  moves: move array;
  }

let null_move = { from_sq = Z.zero; to_sq = Z.zero; promo = Z.zero }

let board_size = Z.of_string "64"

let max_moves = Z.of_string "256"

let inf = Z.of_string "100000000"

let mate_score = Z.of_string "1000000"

let other_color (c: color) : color =
  match c with
  | White -> Black
  | Black -> White

let same_color (c1: color) (c2: color) : bool =
  match (c1, c2) with
  | (White, White) -> true
  | (Black, Black) -> true
  | (_, _) -> false

let abs_int (x: Z.t) : Z.t = if Z.lt x Z.zero then Z.neg x else x

let in_bounds (sq: Z.t) : bool = Z.leq Z.zero sq && Z.lt sq board_size

let file_of (sq: Z.t) : Z.t = Z.rem sq (Z.of_string "8")

let rank_of (sq: Z.t) : Z.t = Z.div sq (Z.of_string "8")

let sq_of (file: Z.t) (rank: Z.t) : Z.t =
  Z.add (Z.mul rank (Z.of_string "8")) file

let coord_ok (file: Z.t) (rank: Z.t) : bool =
  Z.leq Z.zero file && Z.lt file (Z.of_string "8") && Z.leq Z.zero rank && 
                                                      Z.lt rank
                                                      (Z.of_string "8")

let piece_value (k: piece_kind) : Z.t =
  match k with
  | Pawn -> Z.of_string "100"
  | Knight -> Z.of_string "320"
  | Bishop -> Z.of_string "330"
  | Rook -> Z.of_string "500"
  | Queen -> Z.of_string "900"
  | King -> Z.zero

let create_move_buffer (_: unit) : move_buffer =
  { count = Z.zero; moves = Array.make (Z.to_int max_moves) null_move }

let push_move (mb: move_buffer) (from_sq1: Z.t) (to_sq1: Z.t) (promo1: Z.t) :
  unit =
  if Z.lt mb.count (Z.of_int (Array.length mb.moves))
  then begin
    let i = mb.count in
    mb.moves.(Z.to_int i) <- { from_sq = from_sq1; to_sq = to_sq1; promo =
                               promo1 };
    mb.count <- Z.add i Z.one end

let is_enemy (p: position) (sq: Z.t) (side: color) : bool =
  match (p.board).(Z.to_int sq) with
  | Empty -> false
  | Occupied (c, _) -> not (same_color c side)

let is_empty (p: position) (sq: Z.t) : bool =
  match (p.board).(Z.to_int sq) with
  | Empty -> true
  | _ -> false

let try_add_move (p: position) (mb: move_buffer) (from_sq1: Z.t)
                 (side: color) (file: Z.t) (rank: Z.t) (promo1: Z.t) : unit =
  if coord_ok file rank
  then begin
    let to_sq1 = sq_of file rank in
    match (p.board).(Z.to_int to_sq1) with
    | Empty -> push_move mb from_sq1 to_sq1 promo1
    | Occupied (c,
      _) ->
      if not (same_color c side) then push_move mb from_sq1 to_sq1 promo1 end

let add_slider_dir (p: position) (mb: move_buffer) (from_sq1: Z.t)
                   (side: color) (df: Z.t) (dr: Z.t) : unit =
  let f = ref (Z.add (file_of from_sq1) df) in
  let r = ref (Z.add (rank_of from_sq1) dr) in
  let stop = ref false in
  while coord_ok !f !r && not !stop do
    let to_sq1 = sq_of !f !r in
    begin match (p.board).(Z.to_int to_sq1) with
    | Empty -> push_move mb from_sq1 to_sq1 Z.zero
    | Occupied (c,
      _) ->
      if not (same_color c side) then push_move mb from_sq1 to_sq1 Z.zero;
      stop := true
    end;
    f := Z.add !f df;
    r := Z.add !r dr
  done

let add_pawn_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                   (side: color) : unit =
  let f = file_of from_sq1 in
  let r = rank_of from_sq1 in
  match side with
  | White ->
    (let r1 = Z.add r Z.one in
     if coord_ok f r1
     then begin
       let one = sq_of f r1 in
       if is_empty p one
       then begin
         let promo1 = if Z.equal r1 (Z.of_string "7") then Z.one else Z.zero in
         push_move mb from_sq1 one promo1 end;
       if Z.equal r Z.one
       then begin
         let r2 = Z.add r (Z.of_string "2") in
         if coord_ok f r2
         then begin
           let one1 = sq_of f (Z.add r Z.one) in let two = sq_of f r2 in
           if is_empty p one1 && is_empty p two
           then push_move mb from_sq1 two Z.zero end end;
       let cap_r = Z.add r Z.one in
       if coord_ok (Z.sub f Z.one) cap_r
       then begin
         let to_sq1 = sq_of (Z.sub f Z.one) cap_r in
         if is_enemy p to_sq1 side
         then begin
           let promo1 =
             if Z.equal cap_r (Z.of_string "7") then Z.one else Z.zero in
           push_move mb from_sq1 to_sq1 promo1 end end;
       if coord_ok (Z.add f Z.one) cap_r
       then begin
         let to_sq1 = sq_of (Z.add f Z.one) cap_r in
         if is_enemy p to_sq1 side
         then begin
           let promo1 =
             if Z.equal cap_r (Z.of_string "7") then Z.one else Z.zero in
           push_move mb from_sq1 to_sq1 promo1 end end end)
  | Black ->
    (let r1 = Z.sub r Z.one in
     if coord_ok f r1
     then begin
       let one = sq_of f r1 in
       if is_empty p one
       then begin
         let promo1 = if Z.equal r1 Z.zero then Z.one else Z.zero in
         push_move mb from_sq1 one promo1 end;
       if Z.equal r (Z.of_string "6")
       then begin
         let r2 = Z.sub r (Z.of_string "2") in
         if coord_ok f r2
         then begin
           let one1 = sq_of f (Z.sub r Z.one) in let two = sq_of f r2 in
           if is_empty p one1 && is_empty p two
           then push_move mb from_sq1 two Z.zero end end;
       let cap_r = Z.sub r Z.one in
       if coord_ok (Z.sub f Z.one) cap_r
       then begin
         let to_sq1 = sq_of (Z.sub f Z.one) cap_r in
         if is_enemy p to_sq1 side
         then begin
           let promo1 = if Z.equal cap_r Z.zero then Z.one else Z.zero in
           push_move mb from_sq1 to_sq1 promo1 end end;
       if coord_ok (Z.add f Z.one) cap_r
       then begin
         let to_sq1 = sq_of (Z.add f Z.one) cap_r in
         if is_enemy p to_sq1 side
         then begin
           let promo1 = if Z.equal cap_r Z.zero then Z.one else Z.zero in
           push_move mb from_sq1 to_sq1 promo1 end end end)

let add_knight_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                     (side: color) : unit =
  let f = file_of from_sq1 in
  let r = rank_of from_sq1 in
  try_add_move p
  mb
  from_sq1
  side
  (Z.add f Z.one)
  (Z.add r (Z.of_string "2"))
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.add f (Z.of_string "2"))
  (Z.add r Z.one)
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.add f (Z.of_string "2"))
  (Z.sub r Z.one)
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.add f Z.one)
  (Z.sub r (Z.of_string "2"))
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.sub f Z.one)
  (Z.sub r (Z.of_string "2"))
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.sub f (Z.of_string "2"))
  (Z.sub r Z.one)
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.sub f (Z.of_string "2"))
  (Z.add r Z.one)
  Z.zero;
  try_add_move p
  mb
  from_sq1
  side
  (Z.sub f Z.one)
  (Z.add r (Z.of_string "2"))
  Z.zero

let add_king_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                   (side: color) : unit =
  let f = file_of from_sq1 in
  let r = rank_of from_sq1 in
  try_add_move p mb from_sq1 side (Z.sub f Z.one) (Z.sub r Z.one) Z.zero;
  try_add_move p mb from_sq1 side f (Z.sub r Z.one) Z.zero;
  try_add_move p mb from_sq1 side (Z.add f Z.one) (Z.sub r Z.one) Z.zero;
  try_add_move p mb from_sq1 side (Z.sub f Z.one) r Z.zero;
  try_add_move p mb from_sq1 side (Z.add f Z.one) r Z.zero;
  try_add_move p mb from_sq1 side (Z.sub f Z.one) (Z.add r Z.one) Z.zero;
  try_add_move p mb from_sq1 side f (Z.add r Z.one) Z.zero;
  try_add_move p mb from_sq1 side (Z.add f Z.one) (Z.add r Z.one) Z.zero

let add_bishop_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                     (side: color) : unit =
  add_slider_dir p mb from_sq1 side Z.one Z.one;
  add_slider_dir p mb from_sq1 side Z.one (Z.of_string "-1");
  add_slider_dir p mb from_sq1 side (Z.of_string "-1") Z.one;
  add_slider_dir p mb from_sq1 side (Z.of_string "-1") (Z.of_string "-1")

let add_rook_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                   (side: color) : unit =
  add_slider_dir p mb from_sq1 side Z.one Z.zero;
  add_slider_dir p mb from_sq1 side (Z.of_string "-1") Z.zero;
  add_slider_dir p mb from_sq1 side Z.zero Z.one;
  add_slider_dir p mb from_sq1 side Z.zero (Z.of_string "-1")

let add_queen_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                    (side: color) : unit =
  add_bishop_moves p mb from_sq1 side; add_rook_moves p mb from_sq1 side

let add_piece_moves (p: position) (mb: move_buffer) (from_sq1: Z.t)
                    (side: color) (k: piece_kind) : unit =
  match k with
  | Pawn -> add_pawn_moves p mb from_sq1 side
  | Knight -> add_knight_moves p mb from_sq1 side
  | Bishop -> add_bishop_moves p mb from_sq1 side
  | Rook -> add_rook_moves p mb from_sq1 side
  | Queen -> add_queen_moves p mb from_sq1 side
  | King -> add_king_moves p mb from_sq1 side

let generate_moves (p: position) : move_buffer =
  let mb = create_move_buffer () in
  (let o = Z.of_string "63" in let o1 = Z.zero in
   let rec for_loop_to sq =
     if Z.leq sq o
     then begin
       begin match (p.board).(Z.to_int sq) with
       | Empty -> ()
       | Occupied (c,
         k) ->
         if same_color c p.turn then add_piece_moves p mb sq c k
       end;
       for_loop_to (Z.succ sq)
     end
   in for_loop_to o1);
  mb

let evaluate (p: position) : Z.t =
  let score = ref Z.zero in
  (let o = Z.of_string "63" in let o1 = Z.zero in
   let rec for_loop_to1 sq1 =
     if Z.leq sq1 o
     then begin
       begin match (p.board).(Z.to_int sq1) with
       | Empty -> ()
       | Occupied (c,
         k) ->
         (let v = piece_value k in
          if same_color c p.turn
          then score := Z.add !score v
          else score := Z.sub !score v)
       end;
       for_loop_to1 (Z.succ sq1)
     end
   in for_loop_to1 o1);
  !score

let make_move (p: position) (m: move) : cell =
  let captured = (p.board).(Z.to_int m.to_sq) in
  let moved = (p.board).(Z.to_int m.from_sq) in
  p.board.(Z.to_int (m.to_sq)) <- moved;
  p.board.(Z.to_int (m.from_sq)) <- Empty;
  if Z.equal m.promo Z.one
  then begin match (p.board).(Z.to_int m.to_sq) with
  | Occupied (c, Pawn) -> p.board.(Z.to_int (m.to_sq)) <- Occupied (c, Queen)
  | _ -> ()
  end;
  p.turn <- other_color p.turn;
  captured

let unmake_move (p: position) (m: move) (captured: cell) : unit =
  p.turn <- other_color p.turn;
  let moved = (p.board).(Z.to_int m.to_sq) in
  p.board.(Z.to_int (m.from_sq)) <- moved;
  p.board.(Z.to_int (m.to_sq)) <- captured;
  if Z.equal m.promo Z.one
  then begin match (p.board).(Z.to_int m.from_sq) with
  | Occupied (c,
    Queen) ->
    p.board.(Z.to_int (m.from_sq)) <- Occupied (c, Pawn)
  | _ -> ()
  end

let rec negamax (p: position) (depth: Z.t) (alpha: Z.t) (beta: Z.t) : 
  Z.t =
  if Z.leq depth Z.zero
  then evaluate p
  else
    begin
      let mb = generate_moves p in
      if Z.equal mb.count Z.zero
      then Z.add (Z.neg mate_score) depth
      else
        begin
          let best = ref (Z.neg inf) in let a = ref alpha in
          let i = ref Z.zero in let cutoff = ref false in
          while Z.lt !i mb.count && not !cutoff do
            let m = (mb.moves).(Z.to_int !i) in
            let captured = make_move p m in
            let score =
              let o = negamax p (Z.sub depth Z.one) (Z.neg beta) (Z.neg !a) in
              Z.neg o in
            unmake_move p m captured;
            if Z.gt score !best then best := score;
            if Z.gt score !a then a := score;
            if Z.geq !a beta then cutoff := true;
            i := Z.add !i Z.one
          done;
          !best end end

let choose_move (p: position) (depth: Z.t) : move =
  let mb = generate_moves p in
  if Z.equal mb.count Z.zero
  then null_move
  else
    begin
      let best = ref (mb.moves).(Z.to_int Z.zero) in
      let best_score = ref (Z.neg inf) in
      (let o = Z.sub mb.count Z.one in let o1 = Z.zero in
       let rec for_loop_to2 i =
         if Z.leq i o
         then begin
           (let m = (mb.moves).(Z.to_int i) in
            let captured = make_move p m in
            let score =
              let o2 = negamax p (Z.sub depth Z.one) (Z.neg inf) inf in
              Z.neg o2 in
            unmake_move p m captured;
            if Z.gt score !best_score
            then begin best_score := score; best := m end);
           for_loop_to2 (Z.succ i)
         end
       in for_loop_to2 o1);
      !best end

let clear_board (_: unit) : cell array =
  Array.make (Z.to_int board_size) Empty

let put (b: cell array) (file: Z.t) (rank: Z.t) (c: color) (k: piece_kind) :
  unit =
  if coord_ok file rank
  then b.(Z.to_int (sq_of file rank)) <- Occupied (c, k)

let start_position (_: unit) : position =
  let b = clear_board () in
  put b Z.zero Z.zero White Rook;
  put b Z.one Z.zero White Knight;
  put b (Z.of_string "2") Z.zero White Bishop;
  put b (Z.of_string "3") Z.zero White Queen;
  put b (Z.of_string "4") Z.zero White King;
  put b (Z.of_string "5") Z.zero White Bishop;
  put b (Z.of_string "6") Z.zero White Knight;
  put b (Z.of_string "7") Z.zero White Rook;
  (let o = Z.of_string "7" in let o1 = Z.zero in
   let rec for_loop_to3 f =
     if Z.leq f o
     then begin put b f Z.one White Pawn; for_loop_to3 (Z.succ f) end
   in for_loop_to3 o1);
  put b Z.zero (Z.of_string "7") Black Rook;
  put b Z.one (Z.of_string "7") Black Knight;
  put b (Z.of_string "2") (Z.of_string "7") Black Bishop;
  put b (Z.of_string "3") (Z.of_string "7") Black Queen;
  put b (Z.of_string "4") (Z.of_string "7") Black King;
  put b (Z.of_string "5") (Z.of_string "7") Black Bishop;
  put b (Z.of_string "6") (Z.of_string "7") Black Knight;
  put b (Z.of_string "7") (Z.of_string "7") Black Rook;
  (let o = Z.of_string "7" in let o1 = Z.zero in
   let rec for_loop_to4 f1 =
     if Z.leq f1 o
     then begin
       put b f1 (Z.of_string "6") Black Pawn;
       for_loop_to4 (Z.succ f1)
     end
   in for_loop_to4 o1);
  { board = b; turn = White }

let bestmove_from_start (depth: Z.t) : move =
  let p = start_position () in choose_move p depth

