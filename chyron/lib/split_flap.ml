open Core

let rec list_concat ~sep = function
  | [] -> []
  | [ s ] -> s
  | h :: t -> list_concat ~sep t |> List.append (List.append h sep)

module Charset = struct
  type t =
    | Lowers
    | Uppers
    | Numbers
    | Symbols1
    | Symbols2
    | Distros
    | PLs
    | Chars_in_TEXT
  [@@deriving enumerate, sexp]

  let lowers =
    [
      "a";
      "b";
      "c";
      "d";
      "e";
      "f";
      "g";
      "h";
      "i";
      "j";
      "k";
      "l";
      "m";
      "n";
      "o";
      "p";
      "q";
      "r";
      "s";
      "t";
      "u";
      "v";
      "w";
      "x";
      "y";
      "z";
    ]

  let uppers =
    [
      "A";
      "B";
      "C";
      "D";
      "E";
      "F";
      "G";
      "H";
      "I";
      "J";
      "K";
      "L";
      "M";
      "N";
      "O";
      "P";
      "Q";
      "R";
      "S";
      "T";
      "U";
      "V";
      "W";
      "X";
      "Y";
      "Z";
    ]

  let numbers = [ "0"; "1"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9" ]
  let symbols1 = [ "!"; "@"; "#"; "$"; "%"; "^"; "&"; "*"; "("; ")" ]

  let symbols2 =
    [
      "`";
      "~";
      "-";
      "_";
      "=";
      "+";
      "[";
      "]";
      "{";
      "}";
      "\\";
      "|";
      ";";
      ":";
      "'";
      "\"";
      ",";
      "<";
      ".";
      ">";
      "/";
      "?";
    ]

  let distros =
    [
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "󱄛";
      "";
      "";
      "";
      "";
      "󰣨";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "󱄚";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
    ]

  let pls =
    [
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
      "";
    ]

  let chars charsets =
    let rec loop acc = function
      | [] -> List.rev acc |> list_concat ~sep:[]
      | h :: t ->
          let lt =
            match h with
            | Lowers -> lowers
            | Uppers -> uppers
            | Numbers -> numbers
            | Symbols1 -> symbols1
            | Symbols2 -> symbols2
            | Distros -> distros
            | PLs -> pls
            | Chars_in_TEXT -> []
          in
          (loop [@tailcall]) (lt :: acc) t
    in
    loop [] charsets
end

module Justify = struct
  type t = Center | Left | Right [@@deriving enumerate, sexp]
end

module Direction = struct
  type t = Down | Long | Short | Up [@@deriving enumerate, sexp]
end

type alpha = { direction : Direction.t; rotations : int }
type rando = { flip_hi_bound : int; flip_lo_bound : int }

let charset_arg =
  Command.Arg_type.comma_separated ~strip_whitespace:true
    (Command.Arg_type.enumerated_sexpable ~accept_unique_prefixes:true
       ~case_sensitive:false ~list_values_in_help:false
       (module Charset : Command.Enumerable_sexpable with type t = Charset.t))

let justify_arg =
  Command.Arg_type.enumerated_sexpable ~accept_unique_prefixes:true
    ~case_sensitive:false ~list_values_in_help:true
    (module Justify : Command.Enumerable_sexpable with type t = Justify.t)

let direction_arg =
  Command.Arg_type.enumerated_sexpable ~accept_unique_prefixes:true
    ~case_sensitive:false ~list_values_in_help:true
    (module Direction : Command.Enumerable_sexpable with type t = Direction.t)

type t = {
  charsets : Charset.t list;
  custom_chars : string;
  cycles : int;
  flip_sleep : int;
  justify : Justify.t;
  sleep : int;
}

let breakdown wid txt =
  let ltt =
    List.fold txt ~init:[] ~f:(fun acc x ->
        let lt = List.rev (Universal.uc_charlist x) in
        lt :: acc)
    |> List.rev
  in
  let lt_of_lt acc lt =
    let vis = List.length lt in
    if vis > wid then
      let l, r = List.split_n lt (List.length lt asr 1) in
      l :: r :: acc
    else lt :: acc
  in
  let rec loop txt =
    match List.for_all txt ~f:(fun x -> List.length x <= wid) with
    | true -> txt
    | false ->
        List.fold (List.rev txt) ~init:[] ~f:lt_of_lt |> (loop [@tailcall])
  in
  loop ltt

let buildup wid txt =
  let sub = List.sub txt in
  let rec loop acc pos len =
    let predlen = pred len in
    match pos + len > List.length txt with
    | true ->
        let lt = if predlen = 0 then acc else sub ~pos ~len:predlen :: acc in
        List.rev_map lt ~f:(fun x -> list_concat ~sep:[ " " ] x)
    | false -> begin
        let vis = list_concat ~sep:[ " " ] (sub ~pos ~len) |> List.length in
        match Ordering.of_int (compare vis wid) with
        | Less -> (loop [@tailcall]) acc pos (succ len)
        | Greater ->
            (loop [@tailcall]) (sub ~pos ~len:predlen :: acc) (pos + predlen) 1
        | Equal -> (loop [@tailcall]) (sub ~pos ~len :: acc) (pos + len) 1
      end
  in
  loop [] 0 1

let pad wid justify txt =
  let intspace _ = " " in
  let padstr lt =
    let open Justify in
    let diff = wid - List.length lt in
    match (justify, diff = 0) with
    | _, true -> lt
    | Left, false -> list_concat ~sep:[] [ lt; List.init diff ~f:intspace ]
    | Right, false -> list_concat ~sep:[] [ List.init diff ~f:intspace; lt ]
    | Center, false ->
        let r = diff / 2 in
        list_concat ~sep:[]
          [ List.init r ~f:intspace; lt; List.init (diff - r) ~f:intspace ]
  in
  List.map txt ~f:padstr

let extendchars charset textchars custchars =
  let rec loop acc = function
    | [] -> List.append (List.sort acc ~compare:compare_string) charset
    | h :: t ->
        if List.exists (List.append charset acc) ~f:(fun x -> String.( = ) x h)
        then (loop [@tailcall]) acc t
        else (loop [@tailcall]) (h :: acc) t
  in
  loop [] (List.append textchars custchars)

let run_split_flap_rando text
    Universal.{ prefix; suffix; terminator; visual; width }
    { charsets; custom_chars; cycles; flip_sleep; justify; sleep }
    { flip_hi_bound; flip_lo_bound } =
  let finaltex =
    text |> breakdown width |> buildup width |> pad width justify
  in
  let finalchars =
    extendchars (Charset.chars charsets) (List.concat finaltex)
      (Universal.uc_charlist custom_chars)
  in
  let chars_arr = Array.of_list finalchars in
  let len_chars = Array.length chars_arr in
  let buffer = Bytes.create (String.length (String.concat text)) in
  let print, term =
    let open Universal in
    printandterm { prefix; suffix; terminator; visual; width }
  in
  let rec run_workers counts letters flips =
    if flips <= 0 then ()
    else begin
      let line =
        List.map2_exn counts letters ~f:(fun c l ->
            if c < 1 then l
            else Random.int len_chars |> Array.unsafe_get chars_arr)
        |> String.concat
      in
      let llen = String.length line in
      Bytes.From_string.unsafe_blit ~src:line ~src_pos:0 ~dst:buffer ~dst_pos:0
        ~len:llen;
      print buffer 0 llen;
      Universal.Externs.caml_clock_nanosleep flip_sleep;
      (run_workers [@tailcall]) (List.map counts ~f:pred) letters (pred flips)
    end
  in
  let loopandprint wordlist =
    let wl_len = List.length wordlist in
    let wordarray = Array.of_list wordlist in
    let rec loop ticks idx =
      if ticks <= 0 then term ()
      else begin
        run_workers
          (List.init width ~f:(fun _ ->
               Random.int_incl flip_lo_bound flip_hi_bound))
          (Array.unsafe_get wordarray idx)
          (succ flip_hi_bound);
        Universal.Externs.caml_clock_nanosleep sleep;
        let nidx = if idx = pred wl_len then 0 else succ idx in
        (loop [@tailcall]) (pred ticks) nidx
      end
    in
    loop (wl_len * cycles) 0
  in
  ();
  loopandprint finaltex

let run_split_flap_alpha text
    Universal.{ prefix; suffix; terminator; visual; width }
    { charsets; custom_chars; cycles; flip_sleep; justify; sleep }
    { direction; rotations } =
  let finaltex =
    text |> breakdown width |> buildup width |> pad width justify
  in
  let finalchars =
    extendchars (Charset.chars charsets) (List.concat finaltex)
      (Universal.uc_charlist custom_chars)
  in
  let chars_arr = Array.of_list finalchars in
  let len_chars = Array.length chars_arr in
  let find_arr_ind el =
    let rec loop i =
      if String.( = ) el (Array.unsafe_get chars_arr i) then i
      else loop (succ i)
    in
    loop 0
  in
  let arr_inds = List.map finaltex ~f:(fun x -> List.map x ~f:find_arr_ind) in
  (* 
  let randstart =
    List.init width ~f:(fun _ -> Random.int_incl 0 (pred len_chars))
  in
  let fcs, _ =
    List.fold arr_inds ~init:([], randstart) ~f:(fun (acc, last) x ->
        ( List.map2_exn last x ~f:(fun l c ->
              c - l + (len_chars * Random.int_incl 1 rotations))
          :: acc,
          x ))
  in
  let flipcounts = List.rev fcs in

  print_endline (List.to_string ~f:Fn.id finalchars);
  print_endline "";
  print_endline (string_of_int len_chars);
  print_endline "";
  List.iter finaltex ~f:(fun x -> print_endline (List.to_string ~f:Fn.id x));
  print_endline "";
  List.iter arr_inds ~f:(fun x ->
      print_endline (List.to_string ~f:string_of_int x));
  print_endline "";
  print_endline (List.to_string ~f:string_of_int randstart);
  print_endline "";
  List.iter flipcounts ~f:(fun x ->
      print_endline (List.to_string ~f:string_of_int x));

  () *)

  let input_concat = String.concat text in
  let len_input_concat = String.length input_concat in
  let excess_bytes =
    len_input_concat - List.length (Universal.uc_charlist input_concat)
  in
  let buffer = Bytes.create ((width lsl 2) + excess_bytes) in
  let print, term =
    Universal.printandterm
      Universal.{ prefix; suffix; terminator; visual; width }
  in

  let nextinds ind cnt dir =
    if cnt < 1 then ind
    else
      let open Direction in
      match dir with
      | Up -> if ind = pred len_chars then 0 else succ ind
      | _ -> if ind = 0 then pred len_chars else pred ind
  in
  let rec run_workers inds ~counts dirs letters flips =
    if flips <= 0 then ()
    else begin
      let line =
        List.map inds ~f:(fun i -> Array.unsafe_get chars_arr i)
        |> String.concat ~sep:""
      in
      let llen = String.length line in
      Bytes.From_string.unsafe_blit ~src:line ~src_pos:0 ~dst:buffer ~dst_pos:0
        ~len:llen;
      print buffer 0 llen;
      Universal.Externs.caml_clock_nanosleep flip_sleep;

      let ninds = List.map3_exn inds counts dirs ~f:nextinds in

      (run_workers [@tailcall]) ninds ~counts:(List.map counts ~f:pred) dirs
        letters (pred flips)
    end
  in

  print_endline (List.to_string ~f:Fn.id finalchars);
  print_endline "";
  print_endline (string_of_int len_chars);
  print_endline "";
  List.iter finaltex ~f:(fun x -> print_endline (List.to_string ~f:Fn.id x));
  print_endline "";

  let loopandprint wordlist arrinds =
    let wl_len = List.length wordlist in
    let wordarray = Array.of_list wordlist in
    let indsarray = Array.of_list arrinds in
    let rec loop ticks idx =
      print_endline (string_of_int ticks);
      print_endline "";
      if ticks <= 0 then term ()
      else begin
        let inds =
          List.init width ~f:(fun _ -> Random.int_incl 0 (pred len_chars))
        in

        let counts, dirs =
          List.fold2_exn inds (Array.unsafe_get indsarray idx) ~init:([], [])
            ~f:(fun (cnts, drs) crt tgt ->
              let open Direction in
              match direction with
              | Up ->
                  ( (tgt - crt + (len_chars * Random.int_incl 1 rotations))
                    :: cnts,
                    Up :: drs )
              | Down ->
                  ( (crt - tgt + (len_chars * Random.int_incl 1 rotations))
                    :: cnts,
                    Down :: drs )
              | Short -> (
                  match (crt - tgt > 0, abs (crt - tgt) <= len_chars asr 1) with
                  | true, true ->
                      ( crt - tgt
                        + (len_chars * Random.int_incl 0 (pred rotations))
                        :: cnts,
                        Down :: drs )
                  | false, false ->
                      ( (crt - tgt + (len_chars * Random.int_incl 1 rotations))
                        :: cnts,
                        Down :: drs )
                  | true, false ->
                      ( (tgt - crt + (len_chars * Random.int_incl 1 rotations))
                        :: cnts,
                        Up :: drs )
                  | false, true ->
                      ( tgt - crt
                        + (len_chars * Random.int_incl 0 (pred rotations))
                        :: cnts,
                        Up :: drs ))
              | Long -> (
                  match (crt - tgt > 0, abs (crt - tgt) <= len_chars asr 1) with
                  | true, true ->
                      ( (len_chars * Random.int_incl 0 (pred rotations))
                        + len_chars + tgt - crt
                        :: cnts,
                        Up :: drs )
                  | false, false ->
                      ( (len_chars * Random.int_incl 1 rotations)
                        - (len_chars - tgt + crt)
                        :: cnts,
                        Up :: drs )
                  | true, false ->
                      ( (len_chars * Random.int_incl 1 rotations)
                        - (len_chars + (tgt - crt))
                        :: cnts,
                        Down :: drs )
                  | false, true ->
                      ( (len_chars * Random.int_incl 0 (pred rotations))
                        + len_chars + crt - tgt
                        :: cnts,
                        Down :: drs )))
        in
        print_endline (List.to_string ~f:string_of_int inds);
        print_endline "";
        print_endline (List.to_string ~f:string_of_int (List.rev counts));
        print_endline "";
        print_endline
          (List.to_string
             ~f:(fun x -> Direction.sexp_of_t x |> string_of_sexp)
             (List.rev dirs));
        print_endline "";

        run_workers inds ~counts:(List.rev counts) (List.rev dirs)
          (Array.unsafe_get wordarray idx)
          (succ (Stdlib.Option.get (List.max_elt counts ~compare:compare_int)));

        Universal.Externs.caml_clock_nanosleep sleep;
        let nidx = if idx = pred wl_len then 0 else succ idx in
        (loop [@tailcall]) (pred ticks) nidx
      end
    in
    loop (wl_len * cycles) 0
  in
  ();
  loopandprint finaltex arr_inds
