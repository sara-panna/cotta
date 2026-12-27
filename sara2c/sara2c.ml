(* sara2c -- sara を ISO C23 に変換するコンパイラ(さらに C)

   使い方: sara2c [-o 出力.c] ファイル.sara
           出力先を省くと標準出力に書く。出力はランタイム込みの単体の C ファイル。
           sara2c --split -o 出力.c ファイル.sara
           ランタイムを出力の中に入れず、隣に pn.h(使う言葉の表)と pn_rt.c(その中身)として書く。
           出力.c は #include "pn.h" で始まり、#include "pn_rt.c" で終わる、プログラムだけのファイルになる。
           sara2c --par [-o 出力.c] ファイル.sara
           並列束のレーンを、ほかのスレッドでも動かすプログラムにする(par.ml。cc に -pthread を付ける)。
           sara2c --lib -o 出力先/Mod ファイル.sara
           ライブラリとして出力する。出力先/Mod_sara.c と Mod_sara.h と Mod.hs(Haskell の束縛)を書く。
           シグネチャを書いた定義を公開する(受け渡すのは、Int と Int64 と、その組とリスト。libgen.ml)。 *)

let usage () =
  prerr_endline "使い方: sara2c [--par] [--split] [-o 出力.c] ファイル.sara";
  prerr_endline "        sara2c --lib -o 出力先/Mod ファイル.sara   (Mod_sara.c と Mod_sara.h と Mod.hs を書く)";
  exit 2

let write path text = Out_channel.with_open_bin path (fun ch -> output_string ch text)

(* ライブラリには main がなくてよい。ほかの定義が使っていない main は、export に並べていなければ出力しない(最初の呼び出しの前に計算しないように) *)
let drop_main (groups : Core.group list) : Core.group list =
  let uses_main =
    List.exists
      (fun (g : Core.group) ->
        List.exists (fun (d : Core.def) -> d.name <> "main" && Cgen.S.mem "main" (Cgen.fv d.value)) g.defs)
      groups
  in
  if uses_main || List.mem_assoc "main" !Front.last_exports then groups
  else
    List.filter_map
      (fun (g : Core.group) ->
        match List.filter (fun (d : Core.def) -> d.name <> "main") g.defs with
        | [] -> None
        | defs -> Some { g with defs })
      groups

let () =
  let args = List.tl (Array.to_list Sys.argv) in
  let par = List.mem "--par" args in
  let split = List.mem "--split" args in
  let args = List.filter (fun a -> a <> "--par" && a <> "--split") args in
  let lib, out, path =
    match args with
    | [ "--lib"; "-o"; o; p ] | [ "--lib"; p; "-o"; o ] | [ "-o"; o; "--lib"; p ] -> (true, Some o, p)
    | [ "-o"; o; p ] when p <> "--lib" && o <> "--lib" -> (false, Some o, p)
    | [ p; "-o"; o ] when p <> "--lib" && o <> "--lib" -> (false, Some o, p)
    | [ p ] when p <> "-o" && p <> "--lib" -> (false, None, p)
    | _ -> usage ()
  in
  let src = In_channel.with_open_bin path In_channel.input_all in
  let source = Filename.basename path in
  try
    if lib && par then raise (Libgen.Lib_error "--par と --lib は一緒に使えません");
    if lib && split then raise (Libgen.Lib_error "--split と --lib は一緒に使えません");
    if split && out = None then usage ();
    if lib then begin
      let o = Option.get out in
      let modname = Filename.basename o in
      Libgen.check_modname modname;
      let groups = drop_main (Front.compile src) in
      let exports = Libgen.exports_of ~modname src groups in
      if exports = [] then
        raise (Libgen.Lib_error "公開できる定義がありません(export に並べるか、シグネチャを書いた、Int と Int64 と、その組とリストだけを受け渡す定義を公開します)");
      let c, _ = Cgen.generate ~lib:(modname, exports) ~source ~view:(Srcview.of_program ~file:source src) groups in
      (* .hs と同じ名前の .c だと、ghc が両方を Mod.o にしてしまう *)
      write (o ^ "_sara.c") c;
      write (o ^ "_sara.h") (Libgen.header ~source ~modname exports);
      write (o ^ ".hs") (Libgen.haskell ~source ~modname exports)
    end
    else
      let groups = Front.compile src in
      let groups = if par then Par.program groups else groups in
      let c, headers = Cgen.generate ~par ~split ?out:(Option.map Filename.basename out) ~source ~view:(Srcview.of_program ~file:source src) groups in
      match out with
      | None -> print_string c
      | Some o ->
          write o c;
          if split then
            List.iter (fun (name, text) -> write (Filename.concat (Filename.dirname o) name) text)
              (("pn.h", Runtime.pn_h) :: ("pn_rt.c", Runtime.pn_rt_c) :: headers)
  with Front.Compile_error m | Cgen.Cgen_error m | Libgen.Lib_error m ->
    prerr_endline ("コンパイルエラー: " ^ m);
    exit 1
