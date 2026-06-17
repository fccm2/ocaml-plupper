let pop lst = match lst with c::cs -> cs | [] -> []
let ass_pl_low = [
  ('\197', '\129'), ('\197', '\130');
  ('\196', '\132'), ('\196', '\133');
  ('\196', '\152'), ('\196', '\153');
  ('\197', '\154'), ('\197', '\155');
  ('\197', '\185'), ('\197', '\186');
  ('\197', '\187'), ('\197', '\188');
  ('\195', '\147'), ('\195', '\179');
  ('\197', '\131'), ('\197', '\132');
  ('\196', '\134'), ('\196', '\135');
]
let ass_pl_up = [
  ('\197', '\130'), ('\197', '\129');
  ('\196', '\133'), ('\196', '\132');
  ('\196', '\153'), ('\196', '\152');
  ('\197', '\155'), ('\197', '\154');
  ('\197', '\186'), ('\197', '\185');
  ('\197', '\188'), ('\197', '\187');
  ('\195', '\179'), ('\195', '\147');
  ('\197', '\132'), ('\197', '\131');
  ('\196', '\135'), ('\196', '\134');
]

let pl_lower s =
  let n = String.length s in
  let rec aux prev c cc =
    if c >= n then (String.concat "" (List.rev_map (String.make 1) cc)) else
    let current = String.get s c in
    match prev, current with
    | ((Some c_prev), c_curr)
      when List.mem_assoc (c_prev, c_curr) ass_pl_low ->
        let u_esc, c_id = List.assoc (c_prev, c_curr) ass_pl_low in
        aux (Some current) (c+1) (c_id::u_esc::(pop cc))
    | ((_), 'A'..'Z') ->
        let c0 = char_of_int ((int_of_char current) lor 0b00100000) in
        aux (Some current) (c+1) (c0::cc)
    | _ -> aux (Some current) (c+1) (current::cc)
  in
  aux None 0 []

let pl_upper s =
  let n = String.length s in
  let rec aux prev c cc =
    if c >= n then (String.concat "" (List.rev_map (String.make 1) cc)) else
    let current = String.get s c in
    match prev, current with
    | ((Some c_prev), c_curr)
      when List.mem_assoc (c_prev, c_curr) ass_pl_up ->
        let u_esc, c_id = List.assoc (c_prev, c_curr) ass_pl_up in
        aux (Some current) (c+1) (c_id::u_esc::(pop cc))
    | ((_), 'a'..'z') ->
        let c0 = char_of_int ((int_of_char current) lxor 0b00100000) in
        aux (Some current) (c+1) (c0::cc)
    | _ -> aux (Some current) (c+1) (current::cc)
  in
  aux None 0 []

(*
val pl_upper : string -> string
val pl_lower : string -> string
val pl_capitalize : string -> string
val pl_uncapitalize : string -> string
*)
