include Base.String


(* Concatenates n copies of string (in time linear in the length of the result) *)
let repeat (string : string) (n : int) : string =
  Base.String.concat @@ Base.List.init n ~f:(fun _ -> string)


let indent_strings (indentation : int) (strings : string list) : string list =
  let indent string =
    repeat " " indentation ^ string
  in
  List.map ~f:indent strings
