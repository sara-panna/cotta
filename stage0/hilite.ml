(* 色分け。sara-notation の docs/02a-formatter-and-ide.md の「色分け(役割で分ける、Idris 風)」に従う。
   色は補助で、色がなくても意味は変わらない。

   配色は白い背景の値(oklch)。暗い背景では明るさを反転して使う。
   「条件と else の背景」「箱の範囲の背景」は、構文の木が要るので、まだ付けない。 *)

type role = Other | Comment | Str | Num | Tag | Memo | Type | Func | Var | Kw | Sym

(* ---- 色 ---- *)

let dark = ref true   (* 端末の背景が暗いか。起動時に Term.detect_dark で決める *)

let truecolor =
  lazy
    (match Sys.getenv_opt "COLORTERM" with
     | Some s -> s = "truecolor" || s = "24bit"
     | None -> false)

(* oklch(L, C, h度) → sRGB (0〜255) *)
let oklch (l : float) (c : float) (h : float) : int * int * int =
  let hr = h *. Float.pi /. 180. in
  let a = c *. cos hr and b = c *. sin hr in
  let l_ = l +. 0.3963377774 *. a +. 0.2158037573 *. b
  and m_ = l -. 0.1055613458 *. a -. 0.0638541728 *. b
  and s_ = l -. 0.0894841775 *. a -. 1.2914855480 *. b in
  let l3 = l_ ** 3. and m3 = m_ ** 3. and s3 = s_ ** 3. in
  let r = (4.0767416621 *. l3) -. (3.3077115913 *. m3) +. (0.2309699292 *. s3)
  and g = (-1.2684380046 *. l3) +. (2.6097574011 *. m3) -. (0.3413193965 *. s3)
  and bl = (-0.0041960863 *. l3) -. (0.7034186147 *. m3) +. (1.7076147010 *. s3) in
  let gamma x =
    let x = Float.max 0. (Float.min 1. x) in
    if x <= 0.0031308 then 12.92 *. x else (1.055 *. (x ** (1. /. 2.4))) -. 0.055
  in
  let to8 x = int_of_float (Float.round (gamma x *. 255.)) in
  (to8 r, to8 g, to8 bl)

(* 256色の端末向けに、いちばん近い色の番号 *)
let xterm256 (r, g, b) =
  if abs (r - g) < 8 && abs (g - b) < 8 then
    let v = (r + g + b) / 3 in
    if v < 8 then 16 else if v > 248 then 231 else 232 + ((v - 8) * 24 / 240)
  else
    let q v = int_of_float (Float.round (float_of_int v /. 255. *. 5.)) in
    16 + (36 * q r) + (6 * q g) + q b

let color_code ~(bg : bool) (rgb : int * int * int) : string =
  let r, g, b = rgb in
  if Lazy.force truecolor then Printf.sprintf "\027[%d;2;%d;%d;%dm" (if bg then 48 else 38) r g b
  else Printf.sprintf "\027[%d;5;%dm" (if bg then 48 else 38) (xterm256 rgb)

(* (明るさ, 彩度, 色相) の白背景用の値。暗い背景では明るさを 1.15 - L にする(0.5〜0.95 に収める) *)
let fg_of l c h =
  let l = if !dark then Float.min 0.95 (Float.max 0.5 (1.15 -. l)) else l in
  oklch l c h

let spec = function
  | Type -> (0.50, 0.16, 255.)
  | Str | Num | Tag -> (0.52, 0.18, 25.)
  | Func -> (0.50, 0.13, 145.)
  | Var -> (0.48, 0.20, 305.)
  | Memo -> (0.58, 0.14, 65.)
  | Kw -> (0.22, 0., 0.)
  | Sym -> (0.52, 0., 0.)
  | Comment -> (0.55, 0., 0.)
  | Other -> (0.30, 0., 0.)

let reset = "\027[0m"

let sgr (r : role) : string =
  let l, c, h = spec r in
  (if r = Kw then "\027[1m" else "") ^ color_code ~bg:false (fg_of l c h)

(* 琥珀(失敗の道、エラー) *)
let amber () = sgr Memo

(* IDE が足すヒント: 灰色の字に、薄い灰の背景 *)
let hint (s : string) : string =
  let bg = if !dark then oklch 0.215 0. 0. else oklch 0.955 0. 0. in
  color_code ~bg:true bg ^ sgr Sym ^ s ^ reset

(* ---- 字句 ---- *)

let is_space ch = ch = " " || ch = "\n" || ch = "\t" || ch = "\r"
let is_digit ch = String.length ch = 1 && ch.[0] >= '0' && ch.[0] <= '9'
let is_upper ch = String.length ch = 1 && ch.[0] >= 'A' && ch.[0] <= 'Z'

(* 名前に使えない非 ASCII(矢印、数学記号、括弧、全角の約物)は、記号として扱う *)
let is_symbol_cp cp =
  (cp >= 0x2000 && cp <= 0x206F) || (cp >= 0x2190 && cp <= 0x22FF) || (cp >= 0x25A0 && cp <= 0x25FF)
  || (cp >= 0x2900 && cp <= 0x297F) || (cp >= 0x2B00 && cp <= 0x2BFF) || (cp >= 0x3000 && cp <= 0x303F)
  || (cp >= 0xFF00 && cp <= 0xFF20) || (cp >= 0xFF3B && cp <= 0xFF40) || (cp >= 0xFF5B && cp <= 0xFF65)
  || cp = 0xD7 || cp = 0xF7

let is_ident_start ch =
  let n = String.length ch in
  if n = 1 then (ch.[0] >= 'a' && ch.[0] <= 'z') || (ch.[0] >= 'A' && ch.[0] <= 'Z') || ch.[0] = '_'
  else n > 1 && not (is_symbol_cp (Repl.codepoint ch))

let is_ident_char ch = is_ident_start ch || is_digit ch || ch = "'"

type tk = Ws | Cm | St | Nm | Id of string | Mm | Sy of string

let keywords = [ "mod"; "and"; "rec"; "where"; "else"; "type" ]
let long_syms = [ "|->"; "->"; ":="; "=>"; "+|"; "<="; ">="; "<>"; "!="; "==" ]

(* 文字の並びを、字句に切る。(字句, 始まり, 終わり) *)
let tokenize (cs : string array) : (tk * int * int) list =
  let n = Array.length cs in
  let at i = if i < n then cs.(i) else "" in
  let join a b = String.concat "" (Array.to_list (Array.sub cs a (b - a))) in
  let out = ref [] in
  let i = ref 0 in
  while !i < n do
    let st = !i in
    let c = cs.(st) in
    let push k = out := (k, st, !i) :: !out in
    if is_space c then (while !i < n && is_space cs.(!i) do incr i done; push Ws)
    else if c = "(" && at (st + 1) = "*" then begin
      let depth = ref 0 in
      let fin = ref false in
      while !i < n && not !fin do
        if at !i = "(" && at (!i + 1) = "*" then (incr depth; i := !i + 2)
        else if at !i = "*" && at (!i + 1) = ")" then (decr depth; i := !i + 2; if !depth = 0 then fin := true)
        else incr i
      done;
      push Cm
    end
    else if c = "\"" then begin
      incr i;
      while !i < n && cs.(!i) <> "\"" do (if cs.(!i) = "\\" then incr i); incr i done;
      i := min n (!i + 1);
      push St
    end
    else if is_digit c then begin
      while !i < n && (is_digit cs.(!i) || cs.(!i) = "_" || (cs.(!i) = "." && is_digit (at (!i + 1)))) do incr i done;
      push Nm
    end
    else if c = "#" && is_ident_start (at (st + 1)) then begin
      incr i;
      while !i < n && is_ident_char cs.(!i) do incr i done;
      push Mm
    end
    else if is_ident_start c then begin
      while !i < n && is_ident_char cs.(!i) do incr i done;
      push (Id (join st !i))
    end
    else begin
      let rest = join st (min n (st + 3)) in
      let sym =
        List.find_opt (fun s -> String.length rest >= String.length s && String.sub rest 0 (String.length s) = s) long_syms
      in
      (match sym with
       | Some s -> i := st + String.length s; push (Sy s)
       | None -> incr i; push (Sy c))
    end
  done;
  List.rev !out

(* ---- 役割を決める ---- *)

type mode = Expr | Def | Sig | TypeDef

let roles (cs : string array) : role array =
  let res = Array.make (Array.length cs) Other in
  let toks = Array.of_list (tokenize cs) in
  let nt = Array.length toks in
  let fill a b r = for k = a to b - 1 do res.(k) <- r done in
  let significant k = match toks.(k) with (Ws, _, _) | (Cm, _, _) -> false | _ -> true in
  let next_sig k = let j = ref (k + 1) in while !j < nt && not (significant !j) do incr j done; !j in
  let depth = ref 0 in
  let stmt_start = ref true in
  let mode = ref Expr in
  let head = ref false in          (* := の前(定義の頭)にいる *)
  let head_func_done = ref false in
  let after_arrow = ref false in
  let after_prev_dot = ref false in
  let after_type_sep = ref false in (* type の本体で、:= か +| の直後 *)
  let in_sig_type = ref false in
  (* 文のはじめに、先を読んでどの種類の文かを決める *)
  let classify k =
    let j = ref k and d = ref 0 and def = ref false and sg = ref false and ty = ref false and fin = ref false in
    while !j < nt && not !fin do
      (match toks.(!j) with
       | (Sy ("(" | "[" | "{"), _, _) -> incr d
       | (Sy (")" | "]" | "}"), _, _) -> decr d
       | (Sy ";", _, _) when !d <= 0 -> fin := true
       | (Id "type", _, _) when !d = 0 && not !def && not !sg -> ty := true
       | (Sy ":=", _, _) when !d = 0 -> def := true
       | (Sy ":", _, _) when !d = 0 && not !def -> sg := true
       | _ -> ());
      incr j
    done;
    if !ty then TypeDef else if !def then Def else if !sg then Sig else Expr
  in
  Array.iteri
    (fun k (t, a, b) ->
      if significant k then begin
        if !stmt_start then (mode := classify k; head := (!mode = Def || !mode = Sig || !mode = TypeDef); head_func_done := false; in_sig_type := false; after_type_sep := false; stmt_start := false)
      end;
      let prev_arrow = !after_arrow and prev_dot = !after_prev_dot in
      if significant k then (after_arrow := false; after_prev_dot := false);
      match t with
      | Ws -> ()
      | Cm -> fill a b Comment
      | St -> fill a b Str
      | Nm -> fill a b Num
      | Mm -> fill a b Memo
      | Sy s ->
        fill a b Sym;
        (match s with
         | "(" | "[" | "{" -> incr depth
         | ")" | "]" | "}" -> decr depth
         | ";" when !depth <= 0 -> stmt_start := true; mode := Expr; head := false
         | ":=" -> head := false; if !mode = TypeDef then after_type_sep := true
         | ":" -> if !mode = Sig then (head := false; in_sig_type := true)
         | "+|" -> if !mode = TypeDef then after_type_sep := true
         | "->" | "→" -> after_arrow := true
         | "." -> after_prev_dot := true
         | _ -> if s = "→" then after_arrow := true)
      | Id w ->
        let r =
          if List.mem w keywords then begin
            if (w = "and" || w = "rec") && !depth <= 0 then (head := true; head_func_done := false);
            Kw
          end
          else if !mode = TypeDef then begin
            if !head then Type
            else if !after_type_sep then (after_type_sep := false; Tag)
            else Type
          end
          else if !head then begin
            if !mode = Def || !mode = Sig then
              (if not !head_func_done then (head_func_done := true; Func) else Var)
            else Var
          end
          else if !in_sig_type then Type
          else if prev_arrow then Func
          else if (let j = next_sig k in
                   j < nt && (match toks.(j) with (Sy ".", _, _) -> true | _ -> false)
                   && (let j2 = next_sig j in
                       j2 < nt && (match toks.(j2) with (Id w2, _, _) -> is_upper (String.sub w2 0 1) | _ -> false)))
          then Type   (* 型名.構成子 の型名(日本語の型名も) *)
          else if prev_dot then (if is_upper (String.sub w 0 1) then Tag else Var)
          else if String.length w > 0 && is_upper (String.sub w 0 1) then begin
            (* 型名.構成子 の形なら、型名 *)
            let j = next_sig k in
            if j < nt && (match toks.(j) with (Sy ".", _, _) -> true | _ -> false) then Type else Tag
          end
          else Var
        in
        fill a b r)
    toks;
  res

(* 役割の列を、色の指定つきの文字列にする。変わるところだけに指定を入れる *)
let paint_chars (cs : string array) (rs : role array) : string =
  let b = Buffer.create 64 in
  let cur = ref None in
  Array.iteri
    (fun i ch ->
      if ch = "\n" then ()
      else begin
        if !cur <> Some rs.(i) then (Buffer.add_string b (sgr rs.(i) |> fun s -> reset ^ s); cur := Some rs.(i));
        Buffer.add_string b ch
      end)
    cs;
  if !cur <> None then Buffer.add_string b reset;
  Buffer.contents b

(* 1つの文字列に色を付ける(複数行のコメントなどは見ない) *)
let paint (s : string) : string =
  let cs = Array.of_list (Repl.chars_of s) in
  paint_chars cs (roles cs)

(* Repl.render に渡す色の付け方 *)
let render_paint () : Repl.paint =
  { expr = paint;
    hint = (fun s -> hint s);
    final = paint;
    error = (fun s -> amber () ^ s ^ reset) }
