let resitev (idji : int list) =

  let urejeni = List.sort compare idji in

  let pari =
    List.fold_left (fun acc x ->
      match acc with
      | (y, st_pon) :: xs when y = x -> (y, st_pon + 1) :: xs
      | _ -> (x, 1) :: acc)
      [] urejeni

    in
  
  let uredi_po_pogostosti = List.sort (fun (_, p1) (_, p2) -> compare p2 p1) pari in

  match uredi_po_pogostosti with
  | (a, _) :: (b, _) :: (c, _) :: rep -> a * b * c
  | _ -> failwith "Premalo id-jev."


let preberi_vrstice dat =
  let ic = open_in dat in

  let rec zanka acc =
    match input_line ic with
    | vrstica -> zanka (if vrstica = "" then acc else (int_of_string vrstica) :: acc)
    | exception End_of_file -> close_in ic; List.rev acc

  in zanka []


let () = print_int (resitev (preberi_vrstice "input.txt")); print_newline ()
