(* isara の対話環境の中身。端末には触らない部分(区切り・評価・整形)。
   端末の入出力は isara.ml にある。

   いまの作り: 受け付けた定義の文字列を溜めておき、評価のたびに
   「溜めた定義 + it := 式;」を丸ごとコンパイルして走らせる。
   Front は状態をグローバルな参照で持つので、足していくより作り直すほうが安全。
   純粋な言語なので、何度走らせても同じ結果になる。 *)

(* ---- 文字の幅 ---- *)

(* UTF-8 の1文字ずつに分ける *)
let chars_of (s : string) : string list =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let c = Char.code s.[i] in
      let len = if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4 in
      let len = min len (n - i) in
      go (i + len) (String.sub s i len :: acc)
  in
  go 0 []

let codepoint (ch : string) : int =
  let d = String.get_utf_8_uchar ch 0 in
  Uchar.to_int (Uchar.utf_decode_uchar d)

(* 端末での表示幅。全角と絵文字は 2、それ以外は 1 *)
let width_of_char (ch : string) : int =
  let cp = codepoint ch in
  if (cp >= 0x1100 && cp <= 0x115F) || (cp >= 0x2E80 && cp <= 0xA4CF)
     || (cp >= 0xAC00 && cp <= 0xD7A3) || (cp >= 0xF900 && cp <= 0xFAFF)
     || (cp >= 0xFE30 && cp <= 0xFE6F) || (cp >= 0xFF00 && cp <= 0xFF60)
     || (cp >= 0xFFE0 && cp <= 0xFFE6) || (cp >= 0x1F300 && cp <= 0x1FAFF)
     || (cp >= 0x20000 && cp <= 0x3FFFD)
  then 2 else 1

let width (s : string) : int =
  List.fold_left (fun a ch -> a + width_of_char ch) 0 (chars_of s)

(* 幅 w に収まるように切る。切ったら末尾に … を付ける *)
let truncate (s : string) (w : int) : string =
  if width s <= w then s
  else begin
    let b = Buffer.create 16 and used = ref 0 in
    (try
       List.iter
         (fun ch ->
           let cw = width_of_char ch in
           if !used + cw > w - 1 then raise Exit;
           Buffer.add_string b ch; used := !used + cw)
         (chars_of s)
     with Exit -> ());
    Buffer.contents b ^ "…"
  end

let pad (s : string) (w : int) : string = s ^ String.make (max 0 (w - width s)) ' '

(* ---- 式を段に区切る ---- *)

(* 一番外側の -> (または →)で区切る。括弧・文字列・コメントの中は区切らない。
   |-> と ↦ は枝の矢印なので区切らない。
   <, > は比較にも使われるので、括弧としては数えない(<1, 2 -> f> のような書き方は区切ってしまう) *)
let stages (src : string) : string list =
  let n = String.length src in
  let buf = Buffer.create n in
  let out = ref [] in
  let flush () = out := String.trim (Buffer.contents buf) :: !out; Buffer.clear buf in
  let depth = ref 0 and comment = ref 0 and in_str = ref false in
  let i = ref 0 in
  let at s = let l = String.length s in !i + l <= n && String.sub src !i l = s in
  while !i < n do
    let c = src.[!i] in
    if !in_str then begin
      Buffer.add_char buf c;
      if c = '\\' && !i + 1 < n then (Buffer.add_char buf src.[!i + 1]; incr i)
      else if c = '"' then in_str := false;
      incr i
    end else if !comment > 0 then begin
      if at "*)" then (decr comment; Buffer.add_string buf "*)"; i := !i + 2)
      else if at "(*" then (incr comment; Buffer.add_string buf "(*"; i := !i + 2)
      else (Buffer.add_char buf c; incr i)
    end else if at "(*" then (incr comment; Buffer.add_string buf "(*"; i := !i + 2)
    else if c = '"' then (in_str := true; Buffer.add_char buf c; incr i)
    else if c = '(' || c = '[' || c = '{' then (incr depth; Buffer.add_char buf c; incr i)
    else if c = ')' || c = ']' || c = '}' then (decr depth; Buffer.add_char buf c; incr i)
    else if !depth = 0 && at "->" && not (!i > 0 && src.[!i - 1] = '|') then (flush (); i := !i + 2)
    else if !depth = 0 && at "→" then (flush (); i := !i + String.length "→")
    else (Buffer.add_char buf c; incr i)
  done;
  flush ();
  List.rev !out

(* 入力がここで終わりか。括弧・文字列・コメントが開いたままか、-> や := で終わっていたら、まだ続く。
   Enter で「確定する」か「次の行へ進む」かの判断に使う *)
let complete (src : string) : bool =
  let n = String.length src in
  let depth = ref 0 and comment = ref 0 and in_str = ref false in
  let i = ref 0 in
  let at s = let l = String.length s in !i + l <= n && String.sub src !i l = s in
  while !i < n do
    let c = src.[!i] in
    if !in_str then begin
      if c = '\\' && !i + 1 < n then incr i else if c = '"' then in_str := false;
      incr i
    end else if !comment > 0 then begin
      if at "*)" then (decr comment; i := !i + 2)
      else if at "(*" then (incr comment; i := !i + 2)
      else incr i
    end else if at "(*" then (incr comment; i := !i + 2)
    else begin
      if c = '"' then in_str := true
      else if c = '(' || c = '[' || c = '{' then incr depth
      else if c = ')' || c = ']' || c = '}' then decr depth;
      incr i
    end
  done;
  let t = String.trim src in
  let ends p = let l = String.length p and m = String.length t in m >= l && String.sub t (m - l) l = p in
  not !in_str && !comment = 0 && !depth <= 0
  && not (List.exists ends [ "->"; "→"; ":="; "↦" ])

(* 表示用に、改行や続く空白を1つの空白にまとめる(評価には使わない) *)
let collapse (s : string) : string =
  let b = Buffer.create (String.length s) and sp = ref false in
  String.iter
    (fun c ->
      if c = ' ' || c = '\n' || c = '\t' || c = '\r' then sp := true
      else (if !sp && Buffer.length b > 0 then Buffer.add_char b ' '; sp := false; Buffer.add_char b c))
    s;
  Buffer.contents b

(* 定義か式か。:= が一番外側にあるか、rec / type / mod で始まれば定義 *)
let is_definition (src : string) : bool =
  let t = String.trim src in
  let starts p = String.length t >= String.length p && String.sub t 0 (String.length p) = p in
  starts "rec " || starts "type " || starts "mod "
  ||
  let n = String.length src in
  let depth = ref 0 and in_str = ref false and found = ref false in
  String.iteri
    (fun i c ->
      if !in_str then (if c = '"' && (i = 0 || src.[i - 1] <> '\\') then in_str := false)
      else if c = '"' then in_str := true
      else if c = '(' || c = '[' || c = '{' then incr depth
      else if c = ')' || c = ']' || c = '}' then decr depth
      else if c = ':' && !depth = 0 && i + 1 < n && src.[i + 1] = '=' then found := true)
    src;
  !found

(* ---- 評価 ---- *)

type outcome = Value of string | Err of string | Slow | Skipped

exception Timeout

let with_timeout (secs : float) (f : unit -> 'a) : 'a =
  let old = Sys.signal Sys.sigalrm (Sys.Signal_handle (fun _ -> raise Timeout)) in
  let set v = ignore (Unix.setitimer Unix.ITIMER_REAL { Unix.it_interval = 0.; it_value = v }) in
  let finish () = set 0.; Sys.set_signal Sys.sigalrm old in
  set secs;
  match f () with
  | v -> finish (); v
  | exception e -> finish (); raise e

(* "4行目: " のような行番号は、溜めた定義との継ぎ足しの行なので見せない *)
let strip_line (m : string) : string =
  let n = String.length m in
  let i = ref 0 in
  while !i < n && m.[!i] >= '0' && m.[!i] <= '9' do incr i done;
  let tag = "行目: " in
  let l = String.length tag in
  if !i > 0 && !i + l <= n && String.sub m !i l = tag then String.sub m (!i + l) (n - !i - l) else m

type session = { mutable defs : string; limit : float }

let make ?(defs = "") () = { defs; limit = 0.5 }

let guard (limit : float) (f : unit -> outcome) : outcome =
  try with_timeout limit f with
  | Front.Compile_error m -> Err (strip_line m)
  | Core.Runtime_error m -> Err (strip_line m)
  | Stack_overflow -> Err "スタックがあふれました"
  | Timeout -> Slow

(* 名前らしい並びに分ける(main を使っているかの目安) *)
let words (src : string) : string list =
  let b = Buffer.create 16 and out = ref [] in
  let flush () = if Buffer.length b > 0 then (out := Buffer.contents b :: !out; Buffer.clear b) in
  String.iter
    (fun c ->
      if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\'' || Char.code c >= 0x80
      then Buffer.add_char b c else flush ())
    src;
  flush ();
  List.rev !out

(* 式をひとつ評価する *)
let eval (s : session) (expr : string) : outcome =
  guard s.limit (fun () ->
      let defs = Front.compile (s.defs ^ "\nit := " ^ expr ^ " ;\n") in
      (* 読み込んだファイルの main は走らせない(式が main を使うときだけ走る) *)
      let uses_main = List.mem "main" (words expr) in
      let defs = if uses_main then defs else List.filter (fun (d : Core.def) -> d.name <> "main") defs in
      match Core.Env.find_opt "it" (Core.run defs) with
      | Some v -> Value (Core.show v)
      | None -> Err "値がありません")

let terminated (src : string) : string =
  let t = String.trim src in
  if t <> "" && t.[String.length t - 1] = ';' then t else t ^ " ;"

(* 定義として読めるか。読めたら新しい定義の文字列を返す *)
let try_define (s : session) (src : string) : (string, string) result =
  let next = s.defs ^ "\n" ^ terminated src in
  match with_timeout s.limit (fun () -> ignore (Front.compile next)) with
  | () -> Ok next
  | exception Front.Compile_error m -> Error (strip_line m)
  | exception Timeout -> Error "時間切れ"

(* ---- 段ごとの値 ---- *)

type row = { text : string; out : outcome }

(* 入力を段に区切り、各段までの値を出す。
   失敗か時間切れが出たら、それ以降の段は評価しない(値を出さない) *)
let rows (s : session) (input : string) : row list =
  let sts = stages input in
  let stop = ref false in
  List.mapi
    (fun i st ->
      let text = if i = 0 then "  " ^ collapse st else "    -> " ^ collapse st in
      if !stop || st = "" then { text; out = Skipped }
      else begin
        let prefix = String.concat " -> " (List.filteri (fun j _ -> j <= i) sts) in
        let out = eval s prefix in
        (match out with Err _ | Slow -> stop := true | _ -> ());
        { text; out }
      end)
    sts

let preview (s : session) (input : string) : row list =
  if String.trim input = "" then []
  else if is_definition input then
    match try_define s input with
    | Ok _ -> [ { text = "  " ^ collapse input; out = Value "(定義。Enter で足す)" } ]
    | Error m -> [ { text = "  " ^ collapse input; out = Err m } ]
  else rows s input

(* ---- 描く ---- *)

let dim = "\027[2m" and bold = "\027[1m" and amber = "\027[33m" and reset = "\027[0m"

(* 色の付け方。端末の色の指定は、ここではなく呼ぶ側(Hilite)が持つ *)
type paint = {
  expr : string -> string;   (* 段の式 *)
  hint : string -> string;   (* 途中の値 *)
  final : string -> string;  (* 最後の値 *)
  error : string -> string;  (* 失敗・時間切れ *)
}

let no_paint = { expr = Fun.id; hint = Fun.id; final = Fun.id; error = Fun.id }

let basic_paint =
  let wrap c s = c ^ s ^ reset in
  { expr = Fun.id; hint = wrap dim; final = wrap bold; error = wrap amber }

(* 値の列をそろえて、1行ずつの文字列にする。cols は端末の幅(0 なら切らない) *)
let render ?(color = false) ?paint ?(cols = 0) (rs : row list) : string list =
  let p = match paint with Some p -> p | None -> if color then basic_paint else no_paint in
  (* 長い行は切る。端末の幅を超えて折り返すと、描き直しの行数が狂う *)
  let cap = if cols > 0 then max 12 (cols * 2 / 3) else max_int in
  let rs = List.map (fun r -> { r with text = truncate r.text cap }) rs in
  let w = List.fold_left (fun a r -> max a (width r.text)) 0 rs in
  let n = List.length rs in
  List.mapi
    (fun i r ->
      let last = i = n - 1 in
      let tail, paint_tail =
        match r.out with
        | Value v -> ("= " ^ v, if last then p.final else p.hint)
        | Err m -> ("! " ^ m, p.error)
        | Slow -> ("… 時間がかかっています", p.error)
        | Skipped -> ("", Fun.id)
      in
      if tail = "" then p.expr r.text
      else begin
        let head = pad r.text (w + 3) in
        let room = if cols > 0 then max 4 (cols - width head) else max_int in
        p.expr head ^ paint_tail (truncate tail room)
      end)
    rs
