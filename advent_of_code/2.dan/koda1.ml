let indeks = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "Napaka."


let razdalja a b =
  let d = ((b - a) mod 6 + 6) mod 6 in
  if d = 0 then 6 else d


let resitev str =
  let rec aux trenutni_i vsota znaki =
    match znaki with
    | [] -> vsota
    | x :: xs ->
        let i = indeks x in
        aux i (vsota + razdalja trenutni_i i) xs

  in let znaki = List.of_seq (String.to_seq (String.trim str))

in aux 0 0 znaki


let preberi_datoteko ime =
  In_channel.with_open_text ime In_channel.input_all


let () =
  let program = preberi_datoteko "input.txt" in
  print_int (resitev program); print_newline ()


    
  

