(* 上限のない整数(sara の Int)。
   小さい数は OCaml の int のまま持ち(S)、int に収まらない数だけ、2^30 進の桁の列で持つ(B)。
   B の桁は下の桁から並べ、いちばん上の桁は 0 でない。B は S に収まらない数だけ(同じ数の書き方は 1 つ)。
   だから、等しさは構造の等しさ(=)でよい。sara2c の pn_rt.h の大きな数と同じ考え方(あちらは 2^32 進) *)

type t =
  | S of int
  | B of bool * int array (* 負か, 絶対値の桁 *)

let bits = 30
let base = 1 lsl bits
let mask = base - 1

let zero = S 0
let one = S 1
let of_int n = S n

(* ---- 絶対値(桁の列)の計算 ---- *)

let strip a =
  let n = ref (Array.length a) in
  while !n > 0 && a.(!n - 1) = 0 do decr n done;
  if !n = Array.length a then a else Array.sub a 0 !n

(* int の絶対値を桁の列に。min_int の絶対値 2^62 は int に入らないので別に扱う *)
let mag_of_int n =
  if n = min_int then [| 0; 0; 1 lsl (62 - 2 * bits) |]
  else begin
    let n = abs n in
    if n = 0 then [||]
    else if n < base then [| n |]
    else if n < base * base then [| n land mask; n lsr bits |]
    else [| n land mask; (n lsr bits) land mask; n lsr (2 * bits) |]
  end

(* 桁の列(と符号)を、いちばん短い書き方にする *)
let make neg a =
  let a = strip a in
  match Array.length a with
  | 0 -> S 0
  | 1 -> S (if neg then - a.(0) else a.(0))
  | 2 -> let v = a.(0) lor (a.(1) lsl bits) in S (if neg then - v else v)
  | 3 when a.(2) < 1 lsl (62 - 2 * bits) ->
      let v = a.(0) lor (a.(1) lsl bits) lor (a.(2) lsl (2 * bits)) in
      S (if neg then - v else v)
  | 3 when neg && a.(2) = 1 lsl (62 - 2 * bits) && a.(1) = 0 && a.(0) = 0 -> S min_int
  | _ -> B (neg, a)

let parts = function
  | S n -> (n < 0, mag_of_int n)
  | B (neg, a) -> (neg, a)

let cmp_mag a b =
  let la = Array.length a and lb = Array.length b in
  if la <> lb then compare la lb
  else begin
    let i = ref (la - 1) in
    while !i >= 0 && a.(!i) = b.(!i) do decr i done;
    if !i < 0 then 0 else compare a.(!i) b.(!i)
  end

let add_mag a b =
  let a, b = if Array.length a >= Array.length b then a, b else b, a in
  let la = Array.length a and lb = Array.length b in
  let r = Array.make (la + 1) 0 in
  let c = ref 0 in
  for i = 0 to la - 1 do
    let s = a.(i) + (if i < lb then b.(i) else 0) + !c in
    r.(i) <- s land mask;
    c := s lsr bits
  done;
  r.(la) <- !c;
  r

(* a >= b のとき a - b *)
let sub_mag a b =
  let la = Array.length a and lb = Array.length b in
  let r = Array.make la 0 in
  let borrow = ref 0 in
  for i = 0 to la - 1 do
    let s = a.(i) - (if i < lb then b.(i) else 0) - !borrow in
    if s < 0 then (r.(i) <- s + base; borrow := 1) else (r.(i) <- s; borrow := 0)
  done;
  r

let mul_mag a b =
  let la = Array.length a and lb = Array.length b in
  if la = 0 || lb = 0 then [||]
  else begin
    let r = Array.make (la + lb) 0 in
    for i = 0 to la - 1 do
      let c = ref 0 and ai = a.(i) in
      for j = 0 to lb - 1 do
        let t = r.(i + j) + (ai * b.(j)) + !c in
        r.(i + j) <- t land mask;
        c := t lsr bits
      done;
      r.(i + lb) <- !c
    done;
    r
  end

(* 1 桁で割る。商と余り *)
let divmod_small a d =
  let la = Array.length a in
  let q = Array.make la 0 in
  let r = ref 0 in
  for i = la - 1 downto 0 do
    let t = (!r lsl bits) lor a.(i) in
    q.(i) <- t / d;
    r := t mod d
  done;
  (q, !r)

let shl_mag a s =
  if s = 0 then Array.append a [| 0 |]
  else begin
    let la = Array.length a in
    let r = Array.make (la + 1) 0 in
    for i = 0 to la - 1 do
      r.(i) <- r.(i) lor ((a.(i) lsl s) land mask);
      r.(i + 1) <- a.(i) lsr (bits - s)
    done;
    r
  end

let shr_mag a n s =
  (* a の下 n 桁を s ビット右へ *)
  let r = Array.make n 0 in
  for i = 0 to n - 1 do
    let hi = if s = 0 || i + 1 >= Array.length a then 0 else (a.(i + 1) lsl (bits - s)) land mask in
    r.(i) <- (a.(i) lsr s) lor hi
  done;
  r

(* 絶対値どうしの割り算(Knuth の算法 D)。b は 0 でない。商と余り *)
let divmod_mag a b =
  let lb = Array.length b in
  if cmp_mag a b < 0 then ([||], a)
  else if lb = 1 then (let q, r = divmod_small a b.(0) in (q, if r = 0 then [||] else [| r |]))
  else begin
    (* b のいちばん上の桁の最上位ビットが立つまでずらす *)
    let top = b.(lb - 1) in
    let s = ref 0 in
    while (top lsl !s) land (base lsr 1) = 0 do incr s done;
    let s = !s in
    let v = Array.sub (shl_mag b s) 0 lb in
    let u = shl_mag a s in
    let m = Array.length a - lb in
    let q = Array.make (m + 1) 0 in
    let vtop = v.(lb - 1) and vnext = v.(lb - 2) in
    for j = m downto 0 do
      let num = (u.(j + lb) lsl bits) lor u.(j + lb - 1) in
      let qhat = ref (num / vtop) and rhat = ref (num mod vtop) in
      while !rhat < base && (!qhat >= base || !qhat * vnext > (!rhat lsl bits) lor u.(j + lb - 2)) do
        decr qhat;
        rhat := !rhat + vtop
      done;
      (* u[j .. j+lb] から qhat·v を引く *)
      let carry = ref 0 and borrow = ref 0 in
      for i = 0 to lb - 1 do
        let p = (!qhat * v.(i)) + !carry in
        carry := p lsr bits;
        let t = u.(i + j) - (p land mask) - !borrow in
        if t < 0 then (u.(i + j) <- t + base; borrow := 1) else (u.(i + j) <- t; borrow := 0)
      done;
      let t = u.(j + lb) - !carry - !borrow in
      if t >= 0 then u.(j + lb) <- t
      else begin
        (* 引きすぎた。1 つ減らして v を足し戻す *)
        decr qhat;
        let c = ref 0 in
        for i = 0 to lb - 1 do
          let x = u.(i + j) + v.(i) + !c in
          u.(i + j) <- x land mask;
          c := x lsr bits
        done;
        u.(j + lb) <- t + !c
      end;
      q.(j) <- !qhat
    done;
    (q, shr_mag u lb s)
  end

(* ---- 符号つきの計算 ---- *)

let neg = function
  | S n when n <> min_int -> S (- n)
  | x -> let n, a = parts x in make (not n) a

let sign = function
  | S n -> compare n 0
  | B (n, _) -> if n then -1 else 1

let add_big x y =
  let nx, a = parts x and ny, b = parts y in
  if nx = ny then make nx (add_mag a b)
  else if cmp_mag a b >= 0 then make nx (sub_mag a b)
  else make ny (sub_mag b a)

let add x y =
  match x, y with
  | S a, S b ->
      let r = a + b in
      if (a >= 0) = (b >= 0) && (r >= 0) <> (a >= 0) then add_big x y else S r
  | _ -> add_big x y

let sub x y =
  match x, y with
  | S a, S b ->
      let r = a - b in
      if (a >= 0) <> (b >= 0) && (r >= 0) <> (a >= 0) then add_big x (neg y) else S r
  | _ -> add_big x (neg y)

let small_factor = 1 lsl 30

let mul x y =
  match x, y with
  | S a, S b when a > - small_factor && a < small_factor && b > - small_factor && b < small_factor -> S (a * b)
  | _ ->
      let nx, a = parts x and ny, b = parts y in
      make (nx <> ny) (mul_mag a b)

let compare x y =
  match x, y with
  | S a, S b -> Stdlib.compare a b
  | _ ->
      let sx = sign x and sy = sign y in
      if sx <> sy then Stdlib.compare sx sy
      else begin
        let _, a = parts x and _, b = parts y in
        let c = cmp_mag a b in
        if sx < 0 then - c else c
      end

let equal x y = compare x y = 0

(* ユークリッドの割り算: x = y·q + r、0 <= r < |y|。y は 0 でない(呼ぶ側で確かめる) *)
let ediv_rem x y =
  match x, y with
  | S a, S b when not (a = min_int && b = -1) ->
      let q = a / b and r = a mod b in
      if r >= 0 then (S q, S r)
      else if b > 0 then (S (q - 1), S (r + b))
      else (S (q + 1), S (r - b))
  | _ ->
      let nx, a = parts x and ny, b = parts y in
      let q0, r0 = divmod_mag a b in
      let q = make (nx <> ny) q0 and r = make nx r0 in
      if sign r >= 0 then (q, r)
      else
        let absy = make false b in
        ((if ny then add q one else sub q one), add r absy)

let ediv x y = fst (ediv_rem x y)
let erem x y = snd (ediv_rem x y)

let to_int_opt = function S n -> Some n | B _ -> None

let of_int64 n =
  if Int64.compare n (Int64.of_int max_int) <= 0 && Int64.compare n (Int64.of_int min_int) >= 0 then S (Int64.to_int n)
  else begin
    (* 2^62 以上の絶対値。上から 2^30 ずつ *)
    let neg = Int64.compare n 0L < 0 in
    let m = ref n and a = Array.make 3 0 in
    for i = 0 to 2 do
      let d = Int64.to_int (Int64.rem !m (Int64.of_int base)) in
      a.(i) <- abs d;
      m := Int64.div !m (Int64.of_int base)
    done;
    make neg a
  end

let int64_min = of_int64 Int64.min_int
let int64_max = of_int64 Int64.max_int

let to_int64_opt x =
  match x with
  | S n -> Some (Int64.of_int n)
  | B (neg, a) ->
      if compare x int64_min < 0 || compare x int64_max > 0 then None
      else begin
        let v = ref 0L in
        for i = Array.length a - 1 downto 0 do
          v := Int64.add (Int64.mul !v (Int64.of_int base)) (Int64.of_int a.(i))
        done;
        (* 2^63 の絶対値は int64 に入らないが、回り込んで min_int になるので、それで合う *)
        Some (if neg then Int64.neg !v else !v)
      end

let to_string = function
  | S n -> string_of_int n
  | B (neg, a) ->
      let chunks = ref [] and a = ref a in
      while Array.length !a > 0 do
        let q, r = divmod_small !a 1_000_000_000 in
        chunks := r :: !chunks;
        a := strip q
      done;
      let b = Buffer.create 32 in
      if neg then Buffer.add_char b '-';
      (match !chunks with
       | [] -> Buffer.add_char b '0'
       | c :: cs ->
           Buffer.add_string b (string_of_int c);
           List.iter (fun c -> Buffer.add_string b (Printf.sprintf "%09d" c)) cs);
      Buffer.contents b

(* 数字の列(_ を除いたもの)を読む。base は 2、8、10、16。読めない字があれば None *)
let of_digits ~base:b s =
  let digit c =
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ -> 99
  in
  if s = "" then None
  else begin
    let ok = ref true and acc = ref zero and bb = S b in
    String.iter (fun c -> let d = digit c in if d >= b then ok := false else acc := add (mul !acc bb) (S d)) s;
    if !ok then Some !acc else None
  end
