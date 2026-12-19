(* libgen.ml -- sara2c --lib: sara の関数を、外(C と Haskell)から呼べるライブラリにする。

   出力は 3 つ(-o dir/Mod のとき): dir/Mod.c(ランタイム込み)、dir/Mod.h(C の宣言)、dir/Mod.hs(Haskell の束縛)。

   公開する関数(仮の決め。sara-lang にはまだ書いていない):
   - 利用者のソースでシグネチャを書いた定義を公開する。シグネチャのない定義は、中で使うだけ。
   - 境界で受け渡せる型は、いまは Int だけ(C では int64_t、Haskell では Int64)。
     ほかの型が出てくるシグネチャの定義は、警告を出して公開しない。
   - 実行時エラーは、止まらずに値で返す(C では戻り値 1 とメッセージ、Haskell では Left)。 *)

open Core

exception Lib_error of string

type export = Cgen.export

(* シグネチャが Int => … => Int なら、引数の数 *)
let rec int_arity (t : Types.ty) =
  match Types.prune t with
  | Types.TCon ("Int", []) -> Some 0
  | Types.TFun (a, b) -> (
      match Types.prune a with
      | Types.TCon ("Int", []) -> Option.map succ (int_arity b)
      | _ -> None)
  | _ -> None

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

(* 公開する定義。ファイルの先頭に export があれば、並べた名前だけを並べた順に公開し、
   どれも、シグネチャがあって Int だけを受け渡すものでなければならない(でなければコンパイルエラー)。
   export がなければ、シグネチャを書いた定義のうち Int だけを受け渡すものを、定義の順に全部公開する(ほかは警告)。
   Front.compile のあとで呼ぶ(export は Front.last_exports から読む) *)
let exports_of ~(modname : string) (src : string) (groups : group list) : export list =
  let { Front.body; _ } = Front.take_head src in
  let env = Types.add_source Types.empty body in
  let defined = List.concat_map (fun g -> List.map (fun (d : def) -> d.name) g.defs) groups in
  let listed = !Front.last_exports in
  let sig_text name t = name ^ " : " ^ Types.show (Types.new_names ()) t in
  let chosen : (string * Types.ty * int) list =
    if listed <> [] then
      List.map
        (fun (name, l) ->
          match List.assoc_opt name env.sigs with
          | None ->
              raise (Lib_error (Printf.sprintf "%d行目: export の %s にシグネチャがありません(外へ渡す型を書きます)" l name))
          | Some t -> (
              match int_arity t with
              | None ->
                  raise
                    (Lib_error
                       (Printf.sprintf "%d行目: %s は公開できません(外と受け渡せる型は、いまは Int だけです)" l
                          (sig_text name t)))
              | Some arity -> (name, t, arity)))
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
                match int_arity t with
                | None ->
                    prerr_endline ("警告: " ^ sig_text n t ^ " は公開しません(外と受け渡せる型は、いまは Int だけです)");
                    None
                | Some arity -> Some (n, t, arity))
          end)
        defined
    end
  in
  let used = Hashtbl.create 16 in
  Hashtbl.add used (modname ^ "_leaks") ();
  List.mapi
    (fun i (name, t, arity) ->
      let rec pick base k =
        let c = if k = 1 then base else Printf.sprintf "%s%d" base k in
        if Hashtbl.mem used c then pick base (k + 1) else (Hashtbl.add used c (); c)
      in
      let cname = pick (modname ^ "_" ^ c_part i name) 1 in
      { Cgen.sara = name; cname; arity; sigtext = sig_text name t })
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
  add "   どのスレッドからでも同時に呼べる。値は呼び出しの間だけ使い、エラーのときも、その呼び出しで確保したものは全部解放する。 */\n\n";
  List.iter
    (fun (e : export) ->
      let params = List.init e.arity (fun i -> Printf.sprintf "int64_t a%d, " (i + 1)) in
      add (Printf.sprintf "/* %s */\n" (String.map (function '*' | '/' -> '_' | ch -> ch) e.sigtext));
      add (Printf.sprintf "int %s(%sint64_t *out, char *err, size_t err_cap);\n\n" e.cname (String.concat "" params)))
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
  add "import qualified System.IO.Unsafe as U\n\n";
  add "-- | sara の実行時エラー。メッセージは、インタプリタ(isara)の「実行時エラー: 」のあとと同じ文面\n";
  add "newtype SaraError = SaraError P.String\n  deriving (P.Eq, P.Show)\n\n";
  add "-- 呼び出して、結果かエラーを読む。C の関数は、どのスレッドからでも同時に呼べる\n";
  add "sara'call :: (F.Ptr I.Int64 -> CS.CString -> CT.CSize -> P.IO CT.CInt) -> P.IO (P.Either SaraError I.Int64)\n";
  add "sara'call f =\n";
  add "  F.alloca P.$ \\out ->\n";
  add "    F.allocaBytes 512 P.$ \\err -> do\n";
  add "      r <- f out err 512\n";
  add "      if r P.== 0\n";
  add "        then P.fmap P.Right (F.peek out)\n";
  add "        else P.fmap (\\m -> P.Left (SaraError m)) (GF.peekCString E.utf8 err)\n";
  List.iteri
    (fun i ((e : export), n) ->
      let args = List.init e.arity (fun j -> Printf.sprintf "a%d" (j + 1)) in
      let ffi = Printf.sprintf "sara'ffi'%d" (i + 1) in
      add "\n";
      add
        (Printf.sprintf "foreign import ccall safe \"%s\"\n  %s :: %sF.Ptr I.Int64 -> CS.CString -> CT.CSize -> P.IO CT.CInt\n"
           e.cname ffi (String.concat "" (List.map (fun _ -> "I.Int64 -> ") args)));
      add "\n";
      add (Printf.sprintf "-- | %s\n" e.sigtext);
      add
        (Printf.sprintf "%s :: %sP.Either SaraError I.Int64\n" n
           (String.concat "" (List.map (fun _ -> "I.Int64 -> ") args)));
      if e.arity = 0 then add (Printf.sprintf "{-# NOINLINE %s #-}\n" n);
      add
        (Printf.sprintf "%s%s = U.unsafePerformIO (sara'call (%s%s))\n" n
           (String.concat "" (List.map (fun a -> " " ^ a) args))
           ffi
           (String.concat "" (List.map (fun a -> " " ^ a) args))))
    named;
  add "\n-- | 試験用: 呼び出しの終わりに残っていた値の数(参照カウントの漏れ)。いつも 0 のはず\n";
  add (Printf.sprintf "foreign import ccall unsafe \"%s_leaks\"\n  saraLeaks :: P.IO W.Word64\n" modname);
  Buffer.contents b
