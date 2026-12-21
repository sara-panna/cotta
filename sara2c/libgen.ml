(* libgen.ml -- sara2c --lib: sara の関数を、外(C と Haskell)から呼べるライブラリにする。

   出力は 3 つ(-o dir/Mod のとき): dir/Mod.c(ランタイム込み)、dir/Mod.h(C の宣言)、dir/Mod.hs(Haskell の束縛)。

   公開する関数(仮の決め。sara-lang にはまだ書いていない):
   - 利用者のソースでシグネチャを書いた定義を公開する。シグネチャのない定義は、中で使うだけ。
   - 境界で受け渡せる型と、Haskell の型(2026-12-21 に決めた対応):
       Int → Integer、Int64 → Int64、Str → Text、Char → Char、() → ()、
       A* → [a]、(A | B) → (a, b)、二択 u'A +| d'B → Either b a(上のレーンが Right、下が Left)。
     C の形は Cgen.bty と pn_rt.h の説明。ほかの型(和、Float、関数)が出てくるシグネチャの定義は、警告を出して公開しない。
   - 実行時エラーは、止まらずに値で返す(C では戻り値 1 とメッセージ、Haskell では Left)。 *)

open Core

exception Lib_error of string

type export = Cgen.export

(* 境界で受け渡せる型なら、その形 *)
let rec boundary (t : Types.ty) : Cgen.bty option =
  match Types.prune t with
  | Types.TCon ("Int", []) -> Some Cgen.KInt
  | Types.TCon ("Int64", []) -> Some Cgen.KInt64
  | Types.TCon ("Str", []) -> Some Cgen.KStr
  | Types.TCon ("Char", []) -> Some Cgen.KChar
  | Types.TSum (u, d) -> (
      match (boundary u, boundary d) with Some u, Some d -> Some (Cgen.KSum (u, d)) | _ -> None)
  | Types.TList a -> Option.map (fun a -> Cgen.KList a) (boundary a)
  | Types.TTup l ->
      let parts = List.map (fun (_, t) -> boundary t) l in
      if List.for_all Option.is_some parts then Some (Cgen.KTup (List.map Option.get parts)) else None
  | _ -> None

(* シグネチャが T1 => … => R で、どれも受け渡せる型なら、(引数の型, 結果の型) *)
let rec signature (t : Types.ty) =
  match Types.prune t with
  | Types.TFun (a, b) -> (
      match (boundary a, signature b) with
      | Some k, Some (ps, r) -> Some (k :: ps, r)
      | _ -> None)
  | t -> Option.map (fun r -> ([], r)) (boundary t)

let is_ascii_ident s =
  s <> ""
  && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) s
  && not (s.[0] >= '0' && s.[0] <= '9')

(* モジュールの名前は、Haskell のモジュール名と C の名前の頭の両方に使う *)
let check_modname m =
  if not (is_ascii_ident m && m.[0] >= 'A' && m.[0] <= 'Z' && not (String.contains m '_')) then
    raise
      (Lib_error
         ("ライブラリの名前 " ^ m
        ^ " は使えません(英大文字で始まり、英数字だけの名前にしてください。Haskell のモジュール名と、C の名前の頭に使います)"))

(* sara の名前から、C で公開する名前の後ろの部分。英数字だけにする(ほかの言語から引きやすいように) *)
let c_part i name =
  let m = Cgen.mangle name in
  if is_ascii_ident m && not (String.length m >= 2 && String.sub m 0 2 = "v_") then m else Printf.sprintf "f%d" (i + 1)

(* ---- Haskell の名前 ---- *)

let hs_keywords =
  [ "case"; "class"; "data"; "default"; "deriving"; "do"; "else"; "foreign"; "if"; "import"; "in"; "infix";
    "infixl"; "infixr"; "instance"; "let"; "module"; "newtype"; "of"; "then"; "type"; "where"; "_" ]

(* ? は _q にする(C と同じ)。' はそのまま使える。大文字で始まる名前は、関数の名前になれないので頭に sara を足す *)
let hs_base name =
  let b = Buffer.create (String.length name) in
  String.iter (function '?' -> Buffer.add_string b "_q" | '-' -> Buffer.add_char b '_' | c -> Buffer.add_char b c) name;
  let s = Buffer.contents b in
  let s = if s <> "" && s.[0] >= 'A' && s.[0] <= 'Z' then "sara" ^ s else s in
  let s = if s <> "" && (s.[0] = '\'' || (s.[0] >= '0' && s.[0] <= '9')) then "sara_" ^ s else s in
  if List.mem s hs_keywords then s ^ "'" else s

(* 公開する定義。ファイルの最後に export があれば、並べた名前だけを並べた順に公開し、
   どれも、シグネチャがあって受け渡せる型だけのものでなければならない(でなければコンパイルエラー)。
   export がなければ、シグネチャを書いた定義のうち受け渡せる型だけのものを、定義の順に全部公開する(ほかは警告)。
   Front.compile のあとで呼ぶ(export は Front.last_exports から読む) *)
let exports_of ~(modname : string) (src : string) (groups : group list) : export list =
  let { Front.body; _ } = Front.take_head src in
  let env = Types.add_source Types.empty body in
  let defined = List.concat_map (fun g -> List.map (fun (d : def) -> d.name) g.defs) groups in
  let listed = !Front.last_exports in
  let sig_text name t = name ^ " : " ^ Types.show (Types.new_names ()) t in
  let chosen : (string * Types.ty * (Cgen.bty list * Cgen.bty)) list =
    if listed <> [] then
      List.map
        (fun (name, l) ->
          match List.assoc_opt name env.sigs with
          | None ->
              raise (Lib_error (Printf.sprintf "%d行目: export の %s にシグネチャがありません(外へ渡す型を書きます)" l name))
          | Some t -> (
              match signature t with
              | None ->
                  raise
                    (Lib_error
                       (Printf.sprintf "%d行目: %s は公開できません(外と受け渡せる型は、Int、Int64、Str、Char と、その組、リスト、二択だけです)" l
                          (sig_text name t)))
              | Some shape -> (name, t, shape)))
        listed
    else begin
      (* 定義の順に並べる *)
      let seen = Hashtbl.create 16 in
      List.filter_map
        (fun n ->
          if Hashtbl.mem seen n || n = "main" then None
          else begin
            Hashtbl.add seen n ();
            match List.assoc_opt n env.sigs with
            | None -> None
            | Some t -> (
                match signature t with
                | None ->
                    prerr_endline ("警告: " ^ sig_text n t ^ " は公開しません(外と受け渡せる型は、Int、Int64、Str、Char と、その組、リスト、二択だけです)");
                    None
                | Some shape -> Some (n, t, shape))
          end)
        defined
    end
  in
  let used = Hashtbl.create 16 in
  Hashtbl.add used (modname ^ "_leaks") ();
  Hashtbl.add used (modname ^ "_free") ();
  List.mapi
    (fun i (name, t, (params, result)) ->
      let rec pick base k =
        let c = if k = 1 then base else Printf.sprintf "%s%d" base k in
        if Hashtbl.mem used c then pick base (k + 1) else (Hashtbl.add used c (); c)
      in
      let cname = pick (modname ^ "_" ^ c_part i name) 1 in
      { Cgen.sara = name; cname; params; result; sigtext = sig_text name t })
    chosen

(* ---- C の宣言(.h) ---- *)

let header ~(source : string) ~(modname : string) (exports : export list) : string =
  let b = Buffer.create 1024 in
  let add = Buffer.add_string b in
  let guard = "SARA_" ^ String.uppercase_ascii modname ^ "_H" in
  add (Printf.sprintf "/* %s_sara.h -- sara2c --lib が %s から生成した、%s_sara.c の公開する関数の宣言 */\n" modname source modname);
  add (Printf.sprintf "#ifndef %s\n#define %s\n\n#include <stddef.h>\n#include <stdint.h>\n\n" guard guard);
  add "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n";
  add "/* どの関数も、0 を返せば成功で、結果を *out に書く。\n";
  add "   1 を返せば実行時エラーで、メッセージ(UTF-8、NUL 終端)を err に err_cap バイトまで書く(512 バイトあれば切れない)。\n";
  add "   どのスレッドからでも同時に呼べる。値は呼び出しの間だけ使い、エラーのときも、その呼び出しで確保したものは全部解放する。\n\n";
  add "   Int64 は int64_t 1 つ。結果が 64 ビットに収まらなければエラー。\n";
  add "   Int(上限なし)は、引数では (a, a_n, a_limbs) の 3 つ、結果では (*out, *out_n, *out_limbs) の 3 つ。\n";
  add "   桁数 n が 0 なら、値は a(*out)そのもの。0 でなければ、絶対値を |n| 個の 2^32 進の桁(下の桁から)で持ち、\n";
  add "   n が負なら負の数。結果の桁の配列は malloc したもので、呼んだ側が free する(n が 0 なら nullptr)。 */\n\n";
  if List.exists (fun e -> not (Cgen.ints_only e)) exports then begin
    add "/* 整数のほかを受け渡す関数は、値を int64_t の列に平らに並べる: Int64 は 1 語、組は成分を順に、リストは長さのあとに要素を順に。\n";
    add "   Int は桁数 n の 1 語のあと、n が 0 なら値の 1 語、でなければ 2^32 進の桁を 1 語に 1 つずつ |n| 語。\n";
    add "   Char はスカラ値の 1 語。Str は UTF-8 のバイト数の 1 語のあと、バイトを 1 語に 8 つずつ(下のバイトから)。\n";
    add "   二択 u'A +| d'B は、上なら 1、下なら 2 の 1 語のあと、そのレーンの値。\n";
    add "   in には全部の引数を順に並べる。成功すれば *out に結果の列(malloc)と *out_len を書くので、下の関数で手放す */\n";
    add (Printf.sprintf "void %s_free(int64_t *p);\n\n" modname)
  end;
  List.iter
    (fun (e : export) ->
      add (Printf.sprintf "/* %s */\n" (String.map (function '*' | '/' -> '_' | ch -> ch) e.sigtext));
      add (Printf.sprintf "int %s(%s);\n\n" e.cname (Cgen.export_params e)))
    exports;
  add "/* 試験用: 呼び出しの終わりに残っていた値の数(参照カウントの漏れ)。いつも 0 のはず */\n";
  add (Printf.sprintf "uint64_t %s_leaks(void);\n\n" modname);
  add "#ifdef __cplusplus\n}\n#endif\n\n";
  add (Printf.sprintf "#endif /* %s */\n" guard);
  Buffer.contents b

(* ---- Haskell の束縛(.hs) ---- *)

let haskell ~(source : string) ~(modname : string) (exports : export list) : string =
  let used = Hashtbl.create 16 in
  List.iter (fun n -> Hashtbl.replace used n ()) [ "saraLeaks"; "SaraError" ];
  let hs_name (e : export) =
    let base = hs_base e.sara in
    let rec go n = if Hashtbl.mem used n then go (n ^ "'") else (Hashtbl.add used n (); n) in
    go base
  in
  let named = List.map (fun e -> (e, hs_name e)) exports in
  let b = Buffer.create 2048 in
  let add = Buffer.add_string b in
  add (Printf.sprintf "-- %s.hs -- sara2c --lib が %s から生成した Haskell の束縛\n" modname source);
  add (Printf.sprintf "-- ビルド: ghc -optc-std=c2x %s.hs %s_sara.c(C のほうは C23 のコンパイラが要る)\n" modname modname);
  add "{-# LANGUAGE ForeignFunctionInterface #-}\n";
  add (Printf.sprintf "module %s\n  ( SaraError (..)\n" modname);
  List.iter (fun (_, n) -> add (Printf.sprintf "  , %s\n" n)) named;
  add "  , saraLeaks\n  ) where\n\n";
  add "import Prelude ()\n";
  add "import qualified Prelude as P\n";
  add "import qualified Data.Int as I\n";
  add "import qualified Data.Word as W\n";
  add "import qualified Foreign as F\n";
  add "import qualified Foreign.C.String as CS\n";
  add "import qualified Foreign.C.Types as CT\n";
  add "import qualified GHC.Foreign as GF\n";
  add "import qualified GHC.IO.Encoding as E\n";
  add "import qualified System.IO.Unsafe as U\n";
  let rec has_str = function
    | Cgen.KStr -> true
    | Cgen.KList t -> has_str t
    | Cgen.KTup ts -> List.exists has_str ts
    | Cgen.KSum (u, d) -> has_str u || has_str d
    | Cgen.KInt | Cgen.KInt64 | Cgen.KChar -> false
  in
  let uses_text = List.exists (fun (e : export) -> List.exists has_str (e.result :: e.params)) exports in
  if uses_text then begin
    add "import qualified Data.ByteString as BS\n";
    add "import qualified Data.Text as T\n";
    add "import qualified Data.Text.Encoding as TE\n"
  end;
  add "\n";
  add "-- | sara の実行時エラー。メッセージは、インタプリタ(isara)の「実行時エラー: 」のあとと同じ文面\n";
  add "newtype SaraError = SaraError P.String\n  deriving (P.Eq, P.Show)\n\n";
  add "-- 呼び出して、結果かエラーを読む。C の関数は、どのスレッドからでも同時に呼べる\n";
  add "sara'call :: (CS.CString -> CT.CSize -> P.IO CT.CInt) -> P.IO a -> P.IO (P.Either SaraError a)\n";
  add "sara'call f result =\n";
  add "  F.allocaBytes 512 P.$ \\err -> do\n";
  add "    r <- f err 512\n";
  add "    if r P.== 0\n";
  add "      then P.fmap P.Right result\n";
  add "      else P.fmap (\\m -> P.Left (SaraError m)) (GF.peekCString E.utf8 err)\n\n";
  add "-- 結果が Int64 の関数\n";
  add "sara'callInt64 :: (F.Ptr I.Int64 -> CS.CString -> CT.CSize -> P.IO CT.CInt) -> P.IO (P.Either SaraError I.Int64)\n";
  add "sara'callInt64 f = F.alloca P.$ \\out -> sara'call (f out) (F.peek out)\n\n";
  add "-- 結果が Int(上限なし)の関数。桁数が 0 なら値そのもの、でなければ 2^32 進の桁(C が malloc したので free する)\n";
  add "sara'callInteger\n";
  add "  :: (F.Ptr I.Int64 -> F.Ptr I.Int32 -> F.Ptr (F.Ptr W.Word32) -> CS.CString -> CT.CSize -> P.IO CT.CInt)\n";
  add "  -> P.IO (P.Either SaraError P.Integer)\n";
  add "sara'callInteger f =\n";
  add "  F.alloca P.$ \\out -> F.alloca P.$ \\outN -> F.alloca P.$ \\outL ->\n";
  add "    sara'call (f out outN outL) (do\n";
  add "      n <- F.peek outN\n";
  add "      if n P.== 0\n";
  add "        then P.fmap P.toInteger (F.peek out)\n";
  add "        else do\n";
  add "          p <- F.peek outL\n";
  add "          ws <- F.peekArray (P.fromIntegral (P.abs n)) p\n";
  add "          F.free p\n";
  add "          let m = P.foldr (\\w acc -> P.toInteger w P.+ F.shiftL acc 32) 0 ws\n";
  add "          P.return (if n P.< 0 then P.negate m else m))\n\n";
  add "-- Int(上限なし)の引数を渡す。int64 に入れば値そのもの、でなければ絶対値の 2^32 進の桁(下の桁から)\n";
  add "sara'withInteger :: P.Integer -> (I.Int64 -> I.Int32 -> F.Ptr W.Word32 -> P.IO a) -> P.IO a\n";
  add "sara'withInteger x k\n";
  add "  | x P.>= P.toInteger (P.minBound :: I.Int64) P.&& x P.<= P.toInteger (P.maxBound :: I.Int64) =\n";
  add "      k (P.fromInteger x) 0 F.nullPtr\n";
  add "  | P.otherwise =\n";
  add "      F.withArrayLen (limbs (P.abs x)) P.$ \\n p ->\n";
  add "        k 0 (if x P.< 0 then P.negate (P.fromIntegral n) else P.fromIntegral n) p\n";
  add "  where\n";
  add "    limbs :: P.Integer -> [W.Word32]\n";
  add "    limbs 0 = []\n";
  add "    limbs m = P.fromInteger (m F..&. 0xFFFFFFFF) : limbs (F.shiftR m 32)\n";
  if List.exists (fun e -> not (Cgen.ints_only e)) exports then begin
    add "\n-- 組やリストは、Int64 の列に平らに並べて渡す(C の側の宣言を参照)\n";
    add (Printf.sprintf "foreign import ccall unsafe \"%s_free\"\n  sara'free :: F.Ptr I.Int64 -> P.IO ()\n\n" modname);
    add "sara'callL :: (F.Ptr I.Int64 -> CT.CSize -> F.Ptr (F.Ptr I.Int64) -> F.Ptr CT.CSize -> CS.CString -> CT.CSize -> P.IO CT.CInt)\n";
    add "  -> [I.Int64] -> ([I.Int64] -> (a, [I.Int64])) -> P.IO (P.Either SaraError a)\n";
    add "sara'callL f ws get =\n";
    add "  F.withArrayLen ws P.$ \\n inp ->\n";
    add "    F.alloca P.$ \\out -> F.alloca P.$ \\len ->\n";
    add "      sara'call (f inp (P.fromIntegral n) out len) (do\n";
    add "        p <- F.peek out\n";
    add "        k <- F.peek len\n";
    add "        xs <- F.peekArray (P.fromIntegral k) p\n";
    (* the whole list is in Haskell before the C memory goes *)
    add "        P.length xs `P.seq` sara'free p\n";
    add "        P.return (P.fst (get xs)))\n\n";
    add "sara'getI :: [I.Int64] -> (I.Int64, [I.Int64])\n";
    add "sara'getI (x : r) = (x, r)\n";
    add "sara'getI [] = P.error \"sara: a short result\"\n\n";
    add "sara'getL :: ([I.Int64] -> (a, [I.Int64])) -> [I.Int64] -> ([a], [I.Int64])\n";
    add "sara'getL g ws = case sara'getI ws of\n";
    add "  (n, r) -> sara'many n [] r\n";
    add "  where\n";
    add "    sara'many 0 done r = (P.reverse done, r)\n";
    add "    sara'many k done r = case g r of (x, r') -> sara'many (k P.- 1) (x : done) r'\n\n";
    add "-- Int(上限なし)は、桁数のあとに、値か桁\n";
    add "sara'putInteger :: P.Integer -> [I.Int64] -> [I.Int64]\n";
    add "sara'putInteger x rest\n";
    add "  | x P.>= P.toInteger (P.minBound :: I.Int64) P.&& x P.<= P.toInteger (P.maxBound :: I.Int64) =\n";
    add "      0 : P.fromInteger x : rest\n";
    add "  | P.otherwise =\n";
    add "      let ws = limbs (P.abs x)\n";
    add "          n = P.fromIntegral (P.length ws)\n";
    add "      in (if x P.< 0 then P.negate n else n) : ws P.++ rest\n";
    add "  where\n";
    add "    limbs :: P.Integer -> [I.Int64]\n";
    add "    limbs 0 = []\n";
    add "    limbs m = P.fromInteger (m F..&. 0xFFFFFFFF) : limbs (F.shiftR m 32)\n\n";
    add "sara'getInteger :: [I.Int64] -> (P.Integer, [I.Int64])\n";
    add "sara'getInteger ws = case sara'getI ws of\n";
    add "  (0, r) -> case sara'getI r of (v, r') -> (P.toInteger v, r')\n";
    add "  (n, r) -> case P.splitAt (P.fromIntegral (P.abs n)) r of\n";
    add "    (ls, r') ->\n";
    add "      let m = P.foldr (\\w acc -> P.toInteger w P.+ F.shiftL acc 32) 0 ls\n";
    add "      in (if n P.< 0 then P.negate m else m, r')\n\n";
    add "sara'getChar :: [I.Int64] -> (P.Char, [I.Int64])\n";
    add "sara'getChar ws = case sara'getI ws of (c, r) -> (P.toEnum (P.fromIntegral c), r)\n\n";
    add "-- 二択は、上なら 1、下なら 2 のあとに、そのレーンの値。上のレーンが Right\n";
    add "sara'getEither :: ([I.Int64] -> (a, [I.Int64])) -> ([I.Int64] -> (b, [I.Int64])) -> [I.Int64] -> (P.Either b a, [I.Int64])\n";
    add "sara'getEither up down ws = case sara'getI ws of\n";
    add "  (1, r) -> case up r of (x, r') -> (P.Right x, r')\n";
    add "  (2, r) -> case down r of (y, r') -> (P.Left y, r')\n";
    add "  _ -> P.error \"sara: a bad lane\"\n";
    if uses_text then begin
      add "\n-- Str は UTF-8 のバイト数のあとに、バイトを 1 語に 8 つずつ(下のバイトから)\n";
      add "sara'putText :: T.Text -> [I.Int64] -> [I.Int64]\n";
      add "sara'putText t rest = P.fromIntegral (BS.length bs) : go bs\n";
      add "  where\n";
      add "    bs = TE.encodeUtf8 t\n";
      add "    go b\n";
      add "      | BS.null b = rest\n";
      add "      | P.otherwise = case BS.splitAt 8 b of\n";
      add "          (h, tl) -> BS.foldr (\\w acc -> F.shiftL acc 8 F..|. P.fromIntegral w) 0 h : go tl\n\n";
      add "sara'getText :: [I.Int64] -> (T.Text, [I.Int64])\n";
      add "sara'getText ws = case sara'getI ws of\n";
      add "  (n, r) -> case P.splitAt ((P.fromIntegral n P.+ 7) `P.div` 8) r of\n";
      add "    (ls, r') ->\n";
      add "      let bytes = P.take (P.fromIntegral n) (P.concatMap unword ls)\n";
      add "      in (TE.decodeUtf8 (BS.pack bytes), r')\n";
      add "  where\n";
      add "    unword w = [P.fromIntegral (F.shiftR w (8 P.* j)) | j <- [0 .. 7 :: P.Int]]\n"
    end
  end;
  let rec hs_ty = function
    | Cgen.KInt -> "P.Integer"
    | Cgen.KInt64 -> "I.Int64"
    | Cgen.KList t -> "[" ^ hs_ty t ^ "]"
    | Cgen.KTup ts -> "(" ^ String.concat ", " (List.map hs_ty ts) ^ ")"
    | Cgen.KStr -> "T.Text"
    | Cgen.KChar -> "P.Char"
    | Cgen.KSum (u, d) -> "(P.Either " ^ hs_ty d ^ " " ^ hs_ty u ^ ")"
  in
  (* the words of the value named [v], put before the rest of the list *)
  let fresh = ref 0 in
  let next p = incr fresh; p ^ string_of_int !fresh in
  let rec put v = function
    | Cgen.KInt -> Printf.sprintf "(sara'putInteger %s)" v
    | Cgen.KInt64 -> Printf.sprintf "(%s :)" v
    | Cgen.KList t ->
        let x = next "x" in
        Printf.sprintf "(\\k -> P.fromIntegral (P.length %s) : P.foldr (\\%s -> %s) k %s)" v x (put x t) v
    | Cgen.KTup ts ->
        let xs = List.map (fun _ -> next "y") ts in
        let body = List.fold_right2 (fun x t rest -> put x t ^ " P.$ " ^ rest) xs ts "k" in
        Printf.sprintf "(\\k -> case %s of (%s) -> %s)" v (String.concat ", " xs) body
    | Cgen.KStr -> Printf.sprintf "(sara'putText %s)" v
    | Cgen.KChar -> Printf.sprintf "(P.fromIntegral (P.fromEnum %s) :)" v
    | Cgen.KSum (u, d) ->
        let x = next "u" and y = next "d" in
        Printf.sprintf "(\\k -> case %s of { P.Right %s -> 1 : %s k ; P.Left %s -> 2 : %s k })" v x (put x u) y (put y d)
  in
  let rec get = function
    | Cgen.KInt -> "sara'getInteger"
    | Cgen.KInt64 -> "sara'getI"
    | Cgen.KList t -> "(sara'getL " ^ get t ^ ")"
    | Cgen.KTup ts ->
        let xs = List.map (fun _ -> next "z") ts and rs = List.map (fun _ -> next "r") ts in
        let start = next "r" in
        let rec chain from = function
          | [] -> Printf.sprintf "((%s), %s)" (String.concat ", " xs) from
          | (x, r, t) :: more -> Printf.sprintf "case %s %s of (%s, %s) -> %s" (get t) from x r (chain r more)
        in
        Printf.sprintf "(\\%s -> %s)" start (chain start (List.map2 (fun x (r, t) -> (x, r, t)) xs (List.combine rs ts)))
    | Cgen.KStr -> "sara'getText"
    | Cgen.KChar -> "sara'getChar"
    | Cgen.KSum (u, d) -> Printf.sprintf "(sara'getEither %s %s)" (get u) (get d)
  in
  let ffi_arg = function Cgen.KInt -> "I.Int64 -> I.Int32 -> F.Ptr W.Word32 -> " | _ -> "I.Int64 -> " in
  let ffi_res = function
    | Cgen.KInt -> "F.Ptr I.Int64 -> F.Ptr I.Int32 -> F.Ptr (F.Ptr W.Word32) -> "
    | _ -> "F.Ptr I.Int64 -> "
  in
  List.iteri
    (fun i ((e : export), n) ->
      let args = List.mapi (fun j k -> (Printf.sprintf "a%d" (j + 1), k)) e.params in
      let ffi = Printf.sprintf "sara'ffi'%d" (i + 1) in
      if Cgen.ints_only e then begin
        add "\n";
        add
          (Printf.sprintf "foreign import ccall safe \"%s\"\n  %s :: %s%sCS.CString -> CT.CSize -> P.IO CT.CInt\n"
             e.cname ffi (String.concat "" (List.map ffi_arg e.params)) (ffi_res e.result));
        add "\n";
        add (Printf.sprintf "-- | %s\n" e.sigtext);
        add
          (Printf.sprintf "%s :: %sP.Either SaraError %s\n" n
             (String.concat "" (List.map (fun k -> hs_ty k ^ " -> ") e.params))
             (hs_ty e.result));
        if e.params = [] then add (Printf.sprintf "{-# NOINLINE %s #-}\n" n);
        (* Int の引数は sara'withInteger で 3 つにしてから渡す *)
        let call_args =
          String.concat ""
            (List.map
               (fun (a, k) -> match k with Cgen.KInt -> Printf.sprintf " %s'v %s'n %s'l" a a a | _ -> " " ^ a)
               args)
        in
        let callr = match e.result with Cgen.KInt -> "sara'callInteger" | _ -> "sara'callInt64" in
        let body =
          List.fold_right
            (fun (a, k) inner ->
              match k with
              | Cgen.KInt -> Printf.sprintf "sara'withInteger %s (\\%s'v %s'n %s'l -> %s)" a a a a inner
              | _ -> inner)
            args
            (Printf.sprintf "%s (%s%s)" callr ffi call_args)
        in
        add
          (Printf.sprintf "%s%s = U.unsafePerformIO (%s)\n" n
             (String.concat "" (List.map (fun (a, _) -> " " ^ a) args))
             body)
      end
      else begin
        add "\n";
        add
          (Printf.sprintf
             "foreign import ccall safe \"%s\"\n  %s :: F.Ptr I.Int64 -> CT.CSize -> F.Ptr (F.Ptr I.Int64) -> F.Ptr CT.CSize -> CS.CString -> CT.CSize -> P.IO CT.CInt\n"
             e.cname ffi);
        add "\n";
        add (Printf.sprintf "-- | %s\n" e.sigtext);
        add
          (Printf.sprintf "%s :: %sP.Either SaraError %s\n" n
             (String.concat "" (List.map (fun k -> hs_ty k ^ " -> ") e.params))
             (hs_ty e.result));
        if e.params = [] then add (Printf.sprintf "{-# NOINLINE %s #-}\n" n);
        fresh := 0;
        let words = List.fold_right (fun (a, k) rest -> put a k ^ " (" ^ rest ^ ")") args "[]" in
        add
          (Printf.sprintf "%s%s = U.unsafePerformIO (sara'callL %s (%s) %s)\n" n
             (String.concat "" (List.map (fun (a, _) -> " " ^ a) args))
             ffi words (get e.result))
      end)
    named;
  add "\n-- | 試験用: 呼び出しの終わりに残っていた値の数(参照カウントの漏れ)。いつも 0 のはず\n";
  add (Printf.sprintf "foreign import ccall unsafe \"%s_leaks\"\n  saraLeaks :: P.IO W.Word64\n" modname);
  Buffer.contents b
