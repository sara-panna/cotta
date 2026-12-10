(* sara2typst -- さらさら記法を Typst に変換する(紙面記法の清書)

   使い方: sara2typst [オプション] ファイル.sara     (ファイル名が - なら標準入力)
     -o 出力.typ     出力先(省くと標準出力)
     --page 用紙     ページ設定。auto(既定、内容にあわせた大きさ)か a4 など
     --font 名前     先頭に足すフォント(複数可)
     --bare          ページとフォントの設定を出さない(自分の文書へ取り込む用)
     --no-prelude    プレリュードも出さない(別に #include して使う。--bare を含む)
     --prelude       プレリュードだけを出力して終わる *)

let usage () =
  prerr_endline
    "使い方: sara2typst [-o 出力.typ] [--page auto|a4] [--font 名前] [--bare] [--no-prelude] ファイル.sara\n\
    \        sara2typst --prelude";
  exit 2

let () =
  let out = ref None and path = ref None and page = ref (Some "auto") in
  let prelude = ref true and fonts = ref [] and only_prelude = ref false in
  let rec go = function
    | [] -> ()
    | "-o" :: o :: r -> out := Some o; go r
    | "--page" :: p :: r -> page := Some p; go r
    | "--font" :: f :: r -> fonts := !fonts @ [ f ]; go r
    | "--bare" :: r -> page := None; go r
    | "--no-prelude" :: r -> page := None; prelude := false; go r
    | "--prelude" :: r -> only_prelude := true; go r
    | ("-h" | "--help") :: _ -> usage ()
    | p :: r when !path = None && (p = "-" || p = "" || p.[0] <> '-') -> path := Some p; go r
    | _ -> usage ()
  in
  go (List.tl (Array.to_list Sys.argv));
  let write s =
    match !out with
    | None -> print_string s
    | Some o -> Out_channel.with_open_bin o (fun ch -> output_string ch s)
  in
  if !only_prelude then write Prelude.source
  else
    match !path with
    | None -> usage ()
    | Some p -> (
        let src =
          if p = "-" then In_channel.input_all stdin
          else In_channel.with_open_bin p In_channel.input_all
        in
        match Syntax.program src with
        | items ->
            write
              (Render.document ~prelude_src:Prelude.source
                 { Render.prelude = !prelude; page = !page; fonts = !fonts }
                 items)
        | exception Syntax.Error (l, m) ->
            Printf.eprintf "%s:%d: 構文エラー: %s\n" (if p = "-" then "<stdin>" else p) l m;
            exit 1)
