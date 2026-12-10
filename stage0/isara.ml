(* 使い方: isara ファイル.sara      main の値を表示する
           isara --core ファイル.sara  展開した Core を S式で表示する *)

let () =
  let show_core, path =
    match Array.to_list Sys.argv with
    | [ _; "--core"; p ] -> (true, p)
    | [ _; p ] -> (false, p)
    | _ -> prerr_endline "使い方: isara [--core] ファイル.sara"; exit 2
  in
  let src = In_channel.with_open_bin path In_channel.input_all in
  try
    let defs = Front.compile src in
    if show_core then
      List.iter (fun d -> print_endline (Core.def_to_string d)) defs
    else
      let env = Core.run defs in
      match Core.Env.find_opt "main" env with
      | Some v -> print_endline ("main = " ^ Core.show v)
      | None -> prerr_endline "main がありません"; exit 1
  with
  | Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1
  | Core.Runtime_error m -> prerr_endline ("実行時エラー: " ^ m); exit 1
  | Stack_overflow -> prerr_endline "実行時エラー: スタックがあふれました"; exit 1
