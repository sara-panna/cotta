(* sara2c -- さらさら記法を ISO C23 に変換するコンパイラ(さらに C)

   使い方: sara2c [-o 出力.c] ファイル.sara
           出力先を省くと標準出力に書く。出力はランタイム込みの単体の C ファイル。 *)

let usage () =
  prerr_endline "使い方: sara2c [-o 出力.c] ファイル.sara";
  exit 2

let () =
  let out, path =
    match List.tl (Array.to_list Sys.argv) with
    | [ "-o"; o; p ] | [ p; "-o"; o ] -> (Some o, p)
    | [ p ] when p <> "-o" -> (None, p)
    | _ -> usage ()
  in
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Cgen.generate ~source:(Filename.basename path) (Front.compile src) with
  | c -> (
      match out with
      | None -> print_string c
      | Some o -> Out_channel.with_open_bin o (fun ch -> output_string ch c))
  | exception Front.Compile_error m ->
      prerr_endline ("コンパイルエラー: " ^ m);
      exit 1
  | exception Cgen.Cgen_error m ->
      prerr_endline ("コンパイルエラー: " ^ m);
      exit 1
