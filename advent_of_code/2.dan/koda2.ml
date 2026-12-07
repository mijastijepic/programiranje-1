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


let preuredi program =
  let program = String.trim program in
  let stevci = Array.make 6 0 in
  String.iter
    (fun c ->
      let k = indeks c in
      stevci.(k) <- stevci.(k) + 1)
    program;
  let barve = "roygbv" in
  let rec zgradi trenutni_i preostalo acc =
    if preostalo = 0 then List.rev acc
    else
      let rec najdi d =
        let i = (trenutni_i + d) mod 6 in
        if stevci.(i) > 0 then i else najdi (d - 1)
      in
      let k = najdi 6 in
      stevci.(k) <- stevci.(k) - 1;
      zgradi k (preostalo - 1) (barve.[k] :: acc)
  in
  String.of_seq (List.to_seq (zgradi 0 (String.length program) []))


let resitev2 str = resitev (preuredi str)


let preberi_datoteko ime =
  In_channel.with_open_text ime In_channel.input_all


let () =
  let program = preberi_datoteko "input.txt" in
  print_int (resitev2 program); print_newline ()