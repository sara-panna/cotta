(* 端末の部品: キー入力、描画の溜め、画面の大きさ。isara の REPL と TUI で使う *)

type key =
  | Char of string | Left | Right | Up | Down | Home | End | Del | Back
  | Enter | Interrupt | Eof | Kill_line | Kill_word | New_card | Quit | Other

let out = Buffer.create 4096
let emit s = Buffer.add_string out s
let flush_out () = print_string (Buffer.contents out); Buffer.clear out; flush stdout

let size () : int * int =
  try
    let ic = Unix.open_process_in "stty size 2>/dev/null" in
    let l = try input_line ic with End_of_file -> "" in
    ignore (Unix.close_process_in ic);
    match String.split_on_char ' ' (String.trim l) with
    | [ r; c ] -> (int_of_string r, int_of_string c)
    | _ -> (24, 80)
  with _ -> (24, 80)

let columns () =
  try
    let ic = Unix.open_process_in "stty size 2>/dev/null" in
    let l = try input_line ic with End_of_file -> "" in
    ignore (Unix.close_process_in ic);
    match String.split_on_char ' ' (String.trim l) with
    | [ _; c ] -> int_of_string c
    | _ -> 80
  with _ -> 80

let byte_buf = Bytes.create 1
let read_byte () : int option =
  match Unix.read Unix.stdin byte_buf 0 1 with
  | 0 -> None
  | _ -> Some (Char.code (Bytes.get byte_buf 0))
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> Some (-1)

let ready (secs : float) : bool =
  match Unix.select [ Unix.stdin ] [] [] secs with
  | [], _, _ -> false
  | _ -> true
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> false

let read_key () : key option =
  match read_byte () with
  | None -> None
  | Some (-1) -> Some Other
  | Some b ->
    Some
      (match b with
       | 13 | 10 -> Enter
       | 127 | 8 -> Back
       | 3 -> Interrupt
       | 4 -> Eof
       | 1 -> Home
       | 5 -> End
       | 14 -> New_card
       | 17 -> Quit
       | 2 -> Left
       | 6 -> Right
       | 21 -> Kill_line
       | 23 -> Kill_word
       | 27 ->
         if not (ready 0.02) then Other
         else begin
           match read_byte () with
           | Some 91 | Some 79 ->
             let rec params acc =
               match read_byte () with
               | Some c when (c >= 48 && c <= 57) || c = 59 -> params (acc ^ String.make 1 (Char.chr c))
               | Some c -> (acc, c)
               | None -> (acc, 0)
             in
             (match params "" with
              | _, 65 -> Up | _, 66 -> Down | _, 67 -> Right | _, 68 -> Left
              | _, 72 -> Home | _, 70 -> End
              | ("3", 126) -> Del
              | (("1" | "7"), 126) -> Home
              | (("4" | "8"), 126) -> End
              | _ -> Other)
           | _ -> Other
         end
       | b when b >= 32 && b < 127 -> Char (String.make 1 (Char.chr b))
       | b when b >= 0xC0 ->
         let extra = if b < 0xE0 then 1 else if b < 0xF0 then 2 else 3 in
         let bs = Buffer.create 4 in
         Buffer.add_char bs (Char.chr b);
         for _ = 1 to extra do
           match read_byte () with Some c when c >= 0 -> Buffer.add_char bs (Char.chr c) | _ -> ()
         done;
         Char (Buffer.contents bs)
       | _ -> Other)


(* 端末の背景が暗いか。ISARA_THEME=light|dark で決められる。
   指定がなければ、端末に背景色を尋ねる(OSC 11)。答えなければ COLORFGBG、それもなければ暗いとみなす。
   生モードに入ってから呼ぶこと *)
let detect_dark () : bool =
  match Sys.getenv_opt "ISARA_THEME" with
  | Some "light" -> false
  | Some "dark" -> true
  | _ ->
    let from_env () =
      match Sys.getenv_opt "COLORFGBG" with
      | Some s ->
        (match List.rev (String.split_on_char ';' s) with
         | bg :: _ -> (match int_of_string_opt bg with Some n -> n < 7 || n = 8 | None -> true)
         | [] -> true)
      | None -> true
    in
    print_string "\027]11;?\027\\"; flush stdout;
    if not (ready 0.25) then from_env ()
    else begin
      let b = Buffer.create 64 in
      let fin = ref false in
      while not !fin && ready 0.05 do
        match read_byte () with
        | Some c when c >= 0 ->
          Buffer.add_char b (Char.chr c);
          let s = Buffer.contents b in
          let n = String.length s in
          if c = 7 || (n >= 2 && s.[n - 2] = '\027' && s.[n - 1] = '\\') then fin := true
        | _ -> fin := true
      done;
      let s = Buffer.contents b in
      match String.index_opt s ':' with
      | None -> from_env ()
      | Some i ->
        let body = String.sub s (i + 1) (String.length s - i - 1) in
        let parts = String.split_on_char '/' body in
        let comp p =
          let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
          let h = String.of_seq (Seq.filter is_hex (String.to_seq p)) in
          let h = if String.length h > 4 then String.sub h 0 4 else h in
          if h = "" then None
          else Some (float_of_int (int_of_string ("0x" ^ h)) /. float_of_int ((1 lsl (4 * String.length h)) - 1))
        in
        (match List.map comp parts with
         | [ Some r; Some g; Some bl ] -> (0.2126 *. r) +. (0.7152 *. g) +. (0.0722 *. bl) < 0.5
         | _ -> from_env ())
    end
