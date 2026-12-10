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
  (* rec のシグネチャは、and で仲間が続くかもしれないので、; で閉じるまで待つ *)
  let starts p = String.length t >= String.length p && String.sub t 0 (String.length p) = p in
  let has s = let l = String.length s in
    let rec go k = k + l <= String.length t && (String.sub t k l = s || go (k + 1)) in go 0 in
  let open_rec_sig = starts "rec " && has ":" && not (has ":=") && not (ends ";") in
  not !in_str && !comment = 0 && !depth <= 0
  && not (List.exists ends [ "->"; "→"; ":="; "↦" ])
  && not open_rec_sig

(* 表示用に、改行や続く空白を1つの空白にまとめる(評価には使わない) *)
let collapse (s : string) : string =
  let b = Buffer.create (String.length s) and sp = ref false in
  String.iter
    (fun c ->
      if c = ' ' || c = '\n' || c = '\t' || c = '\r' then sp := true
      else (if !sp && Buffer.length b > 0 then Buffer.add_char b ' '; sp := false; Buffer.add_char b c))
    s;
  Buffer.contents b

(* シグネチャ `name : 型` の形か(名前のあとの最初の記号が : )。`(++) : …` や `(:)? : …` のような記号の名前も *)
let is_signature (src : string) : bool =
  let toks = Types.tokenize src in
  let n = Array.length toks in
  let is_colon i = i < n && toks.(i).Types.k = Types.Punct && toks.(i).Types.s = ":" in
  n >= 2
  && (match toks.(0) with
      | { Types.k = Types.Word; _ } -> is_colon 1
      | { Types.k = Types.Punct; s = "("; _ } ->
        (* (記号) または (記号)? の直後に : *)
        let j = Types.match_close toks 0 in
        j > 0 && (is_colon (j + 1) || (j + 1 < n && toks.(j + 1).Types.s = "?" && is_colon (j + 2)))
      | _ -> false)

(* 定義か式か。:= が一番外側にあるか、rec / type / mod で始まれば定義 *)
let is_definition (src : string) : bool =
  let t = String.trim src in
  let starts p = String.length t >= String.length p && String.sub t 0 (String.length p) = p in
  starts "rec " || starts "type " || starts "mod "
  || is_signature t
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

type outcome =
  | Value of string * string   (* 値と、その型のヒント *)
  | TypeOnly of string         (* 値はないが、型は決まっている(実行できない段) *)
  | Err of string | Slow | Skipped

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

(* ---- ヒント ---- *)

(* 値から型の見立てをつくる。型検査ではなく、いま流れている値の形を言うだけ *)
let rec type_of (v : Core.value) : string =
  let rec items acc = function
    | Core.VInject (s, tag, Core.VTuple [| h; t |]) when s = Core.sum1 && tag = Core.tag1 -> items (h :: acc) t
    | Core.VInject (s, tag, Core.VTuple [||]) when s = Core.sum1 && tag = Core.tag2 -> Some (List.rev acc)
    | _ -> None
  in
  match v with
  | Core.VInt _ -> "Int"
  | Core.VStr _ -> "Str"
  | Core.VTuple xs -> "(" ^ String.concat " | " (Array.to_list (Array.map type_of xs)) ^ ")"
  | Core.VFun _ -> "関数"
  | Core.VInject _ ->
    (match items [] v with
     | Some [] -> "A*"
     | Some (h :: _) ->
       let e = type_of h in
       if String.contains e ' ' && e.[0] <> '(' then "(" ^ e ^ ")*" else e ^ "*"
     | None -> "")

(* 定義の頭から、関数が何をもらうかを読む。
   rev acc := _ -> …  なら、引数 acc と、流れてくる値 _。 rec even : Int => Str; なら、宣言した型。 *)
type fn_info = { params : string list; flow : bool; sg : string option }

(* 一番外側の語と記号に切る(括弧の中・文字列・コメントは飛ばす)。(語, 始まり, 終わり) *)
let top_tokens (src : string) : (string * int * int) list =
  let n = String.length src in
  let out = ref [] in
  let i = ref 0 in
  let at s = let l = String.length s in !i + l <= n && String.sub src !i l = s in
  let is_word c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\'' || Char.code c >= 0x80 in
  let skip_group () =
    let depth = ref 0 and fin = ref false in
    while !i < n && not !fin do
      let c = src.[!i] in
      if c = '"' then begin
        incr i;
        while !i < n && src.[!i] <> '"' do (if src.[!i] = '\\' then incr i); incr i done;
        incr i
      end
      else if at "(*" then begin
        let d = ref 1 in
        i := !i + 2;
        while !i < n && !d > 0 do
          if at "(*" then (incr d; i := !i + 2) else if at "*)" then (decr d; i := !i + 2) else incr i
        done
      end
      else begin
        if c = '(' || c = '[' || c = '{' then incr depth
        else if c = ')' || c = ']' || c = '}' then (decr depth; if !depth = 0 then fin := true);
        incr i
      end
    done
  in
  while !i < n do
    let c = src.[!i] in
    let st = !i in
    if c = ' ' || c = '\n' || c = '\t' || c = '\r' then incr i
    else if at "(*" then begin
      let d = ref 1 in
      i := !i + 2;
      while !i < n && !d > 0 do
        if at "(*" then (incr d; i := !i + 2) else if at "*)" then (decr d; i := !i + 2) else incr i
      done
    end
    else if c = '(' || c = '[' || c = '{' then (skip_group (); out := ("(", st, !i) :: !out)
    else if c = '"' then begin
      incr i;
      while !i < n && src.[!i] <> '"' do (if src.[!i] = '\\' then incr i); incr i done;
      incr i;
      out := ("\"", st, min n !i) :: !out
    end
    else if is_word c then begin
      while !i < n && is_word src.[!i] do incr i done;
      out := (String.sub src st (!i - st), st, !i) :: !out
    end
    else if at ":=" then (i := !i + 2; out := (":=", st, !i) :: !out)
    else if at "->" then (i := !i + 2; out := ("->", st, !i) :: !out)
    else if at "→" then (i := !i + String.length "→"; out := ("->", st, !i) :: !out)
    else (incr i; out := (String.make 1 c, st, !i) :: !out)
  done;
  List.rev !out

let is_name w =
  w <> "" && (match w.[0] with '0' .. '9' | '"' | '(' -> false | _ -> true)
  && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\'' || Char.code c >= 0x80) w

(* 定義の文字列から、名前ごとの fn_info を集める *)
let fn_infos (src : string) : (string * fn_info) list =
  let toks = Array.of_list (top_tokens src) in
  let nt = Array.length toks in
  let tok k = let w, _, _ = toks.(k) in w in
  let table = ref [] in
  let set name f = table := (name, f (try List.assoc name !table with Not_found -> { params = []; flow = false; sg = None })) :: List.remove_assoc name !table in
  let stmt_start = ref 0 in
  for k = 0 to nt - 1 do
    if tok k = ";" then stmt_start := k + 1
    else if tok k = ":=" then begin
      (* 頭: 直前の語を、rec / and / 文のはじめまで戻る *)
      let j = ref (k - 1) in
      while !j >= !stmt_start && is_name (tok !j) && not (List.mem (tok !j) [ "rec"; "and"; "mod"; "type"; "where"; "else" ]) do decr j done;
      let head = List.init (k - 1 - !j) (fun m -> tok (!j + 1 + m)) in
      let kw_type = !j >= !stmt_start && tok !j = "type" in
      let flow = k + 2 < nt && tok (k + 1) = "_" && tok (k + 2) = "->" in
      (match head with
       | name :: params when not kw_type -> set name (fun f -> { f with params; flow })
       | _ -> ())
    end
    else if tok k = ":" && k > 0 then begin
      (* シグネチャ: name : 型 ; 。:= がこの文にないときだけ *)
      let e = ref k in
      while !e < nt && tok !e <> ";" do incr e done;
      let has_def = ref false in
      for m = !stmt_start to !e - 1 do if tok m = ":=" then has_def := true done;
      if (not !has_def) && is_name (tok (k - 1)) then begin
        let _, _, a = toks.(k) in
        let b = if !e < nt then (let _, s, _ = toks.(!e) in s) else String.length src in
        let text = String.trim (String.sub src a (b - a)) in
        set (tok (k - 1)) (fun f -> { f with sg = Some text })
      end
    end
  done;
  !table

(* 段の式の、先頭の語が関数なら、何をもらうかのヒントを返す。
   flow_ty は、前の段から流れてくる値の型。引数の型は、引数の式をその場で評価して知る。
   例: (acc: List | _: List Int)  *)
let fn_hint_with (eval_ty : string -> string) (infos : (string * fn_info) list) (stage : string) ~(flow_ty : string option) : string =
  match top_tokens stage with
  | (w, _, e) :: _ when is_name w ->
    (match List.assoc_opt w infos with
     | None -> ""
     | Some f ->
       let sg = match f.sg with Some t -> ": " ^ t | None -> "" in
       if f.params = [] then sg
       else begin
         let n = List.length f.params in
         (* 流れてくる値を、flow の _ か、(_ がなければ)最後の引数が受ける *)
         let explicit = if f.flow then f.params else List.filteri (fun i _ -> i < n - 1) f.params in
         let flow_name = if f.flow then "_" else List.nth f.params (n - 1) in
         let rest = String.trim (String.sub stage e (String.length stage - e)) in
         let ne = List.length explicit in
         let arg_texts =
           if rest = "" then []
           else if ne <= 1 then [ rest ]
           else
             let ts = top_tokens rest in
             if List.length ts = ne then List.map (fun (_, a, b) -> String.sub rest a (b - a)) ts else []
         in
         let supplied = if ne >= 2 && arg_texts = [] && rest <> "" then ne else List.length arg_texts in
         let label name ty = if ty = "" then name else name ^ ": " ^ ty in
         let flow_t = match flow_ty with Some t -> t | None -> "" in
         (* 引数が足りなければ、流れてくる値は足りない最初の引数に入る *)
         let items =
           List.mapi
             (fun i p ->
               if i < supplied then label p (match List.nth_opt arg_texts i with Some t -> eval_ty t | None -> "")
               else if i = supplied && flow_ty <> None then label p flow_t
               else p)
             explicit
           @ [ (if supplied < ne then flow_name else label flow_name flow_t) ]
         in
         "(" ^ String.concat " | " items ^ ")" ^ (if sg = "" then "" else " " ^ sg)
       end)
  | _ -> ""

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
      let defs = Front.compile ~check:false ~pending_ok:true (s.defs ^ "\nit := " ^ expr ^ " ;\n") in
      (* 読み込んだファイルの main は走らせない(式が main を使うときだけ走る) *)
      let uses_main = List.mem "main" (words expr) in
      let defs =
        if uses_main then defs
        else
          List.filter_map
            (fun (g : Core.group) ->
              match List.filter (fun (d : Core.def) -> d.name <> "main") g.defs with
              | [] -> None
              | ds -> Some { g with defs = ds })
            defs
      in
      match Core.Env.find_opt "it" (Core.run defs) with
      | Some v -> Value (Core.show v, type_of v)
      | None -> Err "値がありません")

let terminated (src : string) : string =
  let t = String.trim src in
  if t <> "" && t.[String.length t - 1] = ';' then t else t ^ " ;"

(* 定義として読めるか。読めたら新しい定義の文字列を返す *)
let try_define (s : session) (src : string) : (string, string) result =
  let next = s.defs ^ "\n" ^ terminated src in
  match (if is_signature src then Types.sig_error src else None) with
  | Some m -> Error ("型が読めません: " ^ m)
  | None ->
  match with_timeout s.limit (fun () -> ignore (Front.compile ~pending_ok:true next)) with
  | () -> Ok next
  | exception Front.Compile_error m -> Error (strip_line m)
  | exception Timeout -> Error "時間切れ"

(* ---- 段ごとの値 ---- *)

type row = { text : string; out : outcome; ghost : string }  (* ghost: 関数が何をもらうかのヒント *)

let mk_row text out = { text; out; ghost = "" }

(* 入力を段に区切り、各段までの値を出す。
   失敗か時間切れが出たら、それ以降の段は評価しない(値を出さない) *)
let rows (s : session) (input : string) : row list =
  let sts = stages input in
  let infos = fn_infos s.defs in
  (* シグネチャから決まる型(Types)。標準のシグネチャと、いまの定義のシグネチャを使う *)
  let tenv = Types.add_source (Lazy.force Types.std_env) s.defs in
  let statics = Array.of_list (Types.pipeline tenv sts) in
  let stop = ref false in
  let prev_ty = ref None in
  let eval_ty t = match eval s t with Value (_, ty) -> ty | _ -> "" in
  List.mapi
    (fun i st ->
      (* ->? の段は、stages では "? f" になっている *)
      let is_rail = String.length st > 0 && st.[0] = '?' in
      let text = if i = 0 then "  " ^ collapse st else if is_rail then "    ->" ^ collapse st else "    -> " ^ collapse st in
      let static = statics.(i) in
      let static_ghost =
        match static.Types.error, static.Types.fn_type with
        | Some e, _ -> "! " ^ e
        | None, Some t -> ": " ^ t
        | None, None -> ""
      in
      (* シグネチャがなければ、定義の頭の名前と、流れた値の型から作るヒントを使う *)
      let runtime_hint ~types =
        if st = "" then ""
        else fn_hint_with (if types then eval_ty else fun _ -> "") infos st ~flow_ty:(if types && i > 0 then !prev_ty else None)
      in
      if !stop || st = "" then
        let out =
          match static.Types.out_type with
          | Some t when st <> "" && static.Types.error = None -> TypeOnly t
          | _ -> Skipped
        in
        { text; out; ghost = (if static_ghost <> "" then static_ghost else runtime_hint ~types:false) }
      else begin
        let prefix =
          List.filteri (fun j _ -> j <= i) sts
          |> List.mapi (fun j x -> if j = 0 then x else if String.length x > 0 && x.[0] = '?' then " ->" ^ x else " -> " ^ x)
          |> String.concat ""
        in
        let out = eval s prefix in
        (match out with Err _ | Slow -> stop := true | _ -> ());
        (* ヒントは、この段の値で prev_ty を書き換える前に作る *)
        let ghost =
          if static_ghost <> "" then static_ghost
          else match out with Value _ -> runtime_hint ~types:true | _ -> runtime_hint ~types:false
        in
        (match out with Value (_, ty) -> prev_ty := (if ty = "" then None else Some ty) | _ -> prev_ty := None);
        (* 値の型は、シグネチャから決まっていればそれ。なければ、流れた値の形 *)
        let out =
          match out, static.Types.out_type with
          | Value (v, _), Some t when static.Types.closed -> Value (v, t)
          | Value (v, _), _ when static.Types.error <> None -> Value (v, "")
          | o, _ -> o
        in
        { text; out; ghost }
      end)
    sts

let preview (s : session) (input : string) : row list =
  if String.trim input = "" then []
  else if is_definition input then
    match try_define s input with
    | Ok _ -> [ mk_row ("  " ^ collapse input) (Value ("(定義。Enter で足す)", "")) ]
    | Error m -> [ mk_row ("  " ^ collapse input) (Err m) ]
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
  let full (r : row) = if r.ghost = "" then r.text else r.text ^ "  " ^ r.ghost in
  let rs =
    List.map
      (fun (r : row) ->
        let r = { r with text = truncate r.text cap } in
        if width (full r) > cap then { r with ghost = "" } else r)
      rs
  in
  let w = List.fold_left (fun a r -> max a (width (full r))) 0 rs in
  let n = List.length rs in
  List.mapi
    (fun i (r : row) ->
      let last = i = n - 1 in
      let tail, paint_tail, ty =
        match r.out with
        | Value (v, ty) -> ("= " ^ v, (if last then p.final else p.hint), ty)
        | Err m -> ("! " ^ m, p.error, "")
        | Slow -> ("… 時間がかかっています", p.error, "")
        | TypeOnly t -> (": " ^ t, p.hint, "")
        | Skipped -> ("", Fun.id, "")
      in
      let paint_ghost g = if String.length g >= 2 && String.sub g 0 2 = "! " then p.error g else p.hint g in
      let shown_head = p.expr r.text ^ (if r.ghost = "" then "" else "  " ^ paint_ghost r.ghost) in
      if tail = "" then shown_head
      else begin
        let head_w = w + 3 in
        let head = shown_head ^ String.make (max 0 (head_w - width (full r))) ' ' in
        let room = if cols > 0 then max 4 (cols - head_w) else max_int in
        let t = truncate tail room in
        let tytail = if ty = "" then "" else "  : " ^ ty in
        let ty_shown = if tytail <> "" && (cols = 0 || width t + width tytail <= room) then p.hint tytail else "" in
        head ^ paint_tail t ^ ty_shown
      end)
    rs
