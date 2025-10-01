(*--------------------1--------------------*)
(*1_a*)
let rec fact n =
    let rec aux n acc =
        if n = 0 then acc
        else aux (n - 1) (n * acc)
    in
    aux n 1
      
(* precondition : n >= 0 *)
(* if n = 0 then
0
else if n = 1 then
n
else
n * fact (n-1) *)

(*1_b*)
let nb_bit_pos n = 
    (* precondition : n >= 0 *)
    let rec aux n c =
        if n = 0 then
        c
        else
        aux (n lsr 1) (c + if (n land 1) = 1 then 1 else 0)
    in
    aux n 0

(*--------------------2--------------------*)
let rec fibo n =
    (* precondition : n >= 0 *)
    let rec aux i a b = 
        if i = n then
        a
        else
        aux (i + 1) b (a + b)
    in
    aux 0 0 1

(*--------------------3--------------------*)
(*3a*)
let palindrome s =
    let rec aux i j =
        if i >= j then
        true
        else if String.get s i <> String.get s j then
        false
        else
        aux (i + 1) (j - 1)
    in
    aux 0 (String.length s - 1)
(* precondition : string s is not empty *)

(*3b*)
let compare m1 m2 =
    let rec aux i = 
        if String.get m1 i < String.get m2 i then
            true
        else if String.get m1 i > String.get m2 i then
            false
        else if i = (String.length m1) - 1 then
            true
        else if i = (String.length m2) - 1 then
            false
        else
            aux (i + 1)
    in
    aux 0
(* precondition : string m1 and m2 are not empty*)

(*3c*)
let factor m1 m2 =
    let rec aux i j =
        if String.length m1 > String.length m2 then
            false
        else if i = String.length m1 then
            true
        else if String.get m1 i <> String.get m2 j then
            aux 0 (j + if String.get m1 (i + 1) <> String.get m2 j then 0 else 1)
        else
            aux (i + 1) (j + 1)
    in
    aux 0 0
(* precondition : string m1 and m2 are not empty*)

(*--------------------4--------------------*)
(*4a*)
let split l =
    let rec aux l acc1 acc2 toggle =
      match l with
      | [] -> (List.rev acc1, List.rev acc2)
      | x :: xs ->
          if toggle then aux xs (x :: acc1) acc2 false
          else aux xs acc1 (x :: acc2) true
    in
    aux l [] [] true
  
(* precondition : list l is not empty *)  

let merge l1 l2 =
    let rec aux l1 l2 acc =
      match (l1, l2) with
      | ([], _) -> List.rev_append acc l2
      | (_, []) -> List.rev_append acc l1
      | (x :: xs, y :: ys) ->
          if x < y then aux xs l2 (x :: acc)
          else aux l1 ys (y :: acc)
    in
    aux l1 l2 []
(* precondition : list l1 and l2 are sorted in ascending order *)

let sort l =
    let rec sort_stack stack =
      match stack with
      | [] -> []
      | [x] -> x
      | l1 :: l2 :: rest ->
          let merged = merge l1 l2  in
          sort_stack (merged :: rest)
    in
    (* 將 list 拆成長度為1的單元素 list *)
    let rec to_singletons l acc =
      match l with
      | [] -> List.rev acc
      | x :: xs -> to_singletons xs ([x] :: acc)
    in
    sort_stack (to_singletons l [])
  
(* let sort l =
    let rec aux l =
      match l with
      | [] -> []
      | [x] -> [x]
      | _ ->
          let (left, right) = split l in
          merge (aux left) (aux right)
    in
    aux l *)
(* precondition : list l is not empty *)

(*--------------------5--------------------*)
(*5_a*)
let square_sum l = List.fold_left (fun acc x -> acc + x * x) 0 l
(* precondition : list l is not empty *)

(*5_b*)
let find_opt x l =
    let f (acc, i) y =
      match acc with
      | Some _ -> (acc, i)          
      | None ->
          if y = x then (Some i, i) 
          else (None, i + 1)
    in
    fst (List.fold_left f (None, 0) l)
  
(* let find_opt x l = 
    List.fold_left (fun acc y -> 
        match acc with
        | Some _ -> acc
        | None -> if x = y then Some y else None
    ) None l *)
    (* let rec aux l =
        match l with
        | [] -> None
        | y :: ys -> if x = y then Some y else aux ys
    in
    aux l *)
(* precondition : list l is not empty *)

(*--------------------6--------------------*)
let l = List.init 1_000_000 (fun i -> i + 1)
let rev l =
    let rec aux l acc =
      match l with
      | [] -> acc
      | x :: xs -> aux xs (x :: acc)
    in
    aux l []
let map f l =
    let rec aux l acc =
        match l with
        | [] -> rev acc
        | x :: xs -> aux xs (f x :: acc)
    in
    aux l []
(* precondition : list l is not empty *)

(* let l = 
    let rec aux n acc =
        if n > 1000000 then
        List.rev acc
        else
        aux (n + 1) (n :: acc)
    in
    aux 1 [] *)
(* expected output: [1; 2; 3; ...; 100] *)
(*--------------------7--------------------*)
(*under construction*)
(* type 'a seq =
    | Elt of 'a
    | Seq of int * 'a seq * 'a seq  (* int: tree len*)

let (@@) s1 s2 =
let len1 = match s1 with
    | Elt _ -> 1
    | Seq (n, _, _) -> n
in
let len2 = match s2 with
    | Elt _ -> 1
    | Seq (n, _, _) -> n
in
Seq (len1 + len2, s1, s2)

let rec hd s =
match s with
| Elt x -> x
| Seq (_, s1, _) -> hd s1

let rec tl s =
    match s with
    | Elt _ -> failwith "tl on empty sequence"
    | Seq (n, s1, s2) ->
        match s1 with
        | Elt _ -> s2
        | Seq (n1, l, r) ->
            let new_s1 = tl s1 in
            let new_len = n - 1 in
            Seq (new_len, new_s1, s2)

let rec mem x s =
match s with
| Elt y -> x = y
| Seq (_, s1, s2) -> mem x s1 || mem x s2

let rec rev s =
    match s with
    | Elt x -> Elt x
    | Seq (n, s1, s2) ->
        let s1' = rev s1 in
        let s2' = rev s2 in
        Seq (n, s2', s1')

let rec map f s =
match s with
| Elt x -> Elt (f x)
| Seq (n, s1, s2) -> Seq (n, map f s1, map f s2)

let rec fold_left f acc s =
match s with
| Elt x -> f acc x
| Seq (_, s1, s2) ->
    let acc' = fold_left f acc s1 in
    fold_left f acc' s2

let rec fold_right f s acc =
match s with
| Elt x -> f x acc
| Seq (_, s1, s2) ->
    let acc' = fold_right f s2 acc in
    fold_right f s1 acc'


let seq2list s =
let rec aux s acc =
    match s with
    | Elt x -> x :: acc
    | Seq (_, s1, s2) -> aux s1 (aux s2 acc)
in
aux s [] |> List.rev

let find_opt x s =
let rec aux s idx =
    match s with
    | Elt y -> if x = y then Some idx else None
    | Seq (len1, s1, s2) ->
        match aux s1 idx with
        | Some i -> Some i
        | None -> aux s2 (idx + len1 / 2)  (* 左樹長度 = len1 / 2 *)
in
aux s 0

(*------------------ nth O(log n) ------------------*)
let rec nth s n =
match s with
| Elt x -> if n = 0 then x else failwith "nth: index out of bounds"
| Seq (len, s1, s2) ->
    let len1 = match s1 with
        | Elt _ -> 1
        | Seq (n, _, _) -> n
    in
    if n < len1 then nth s1 n
    else nth s2 (n - len1) *)

(*--------------------output--------------------*)
let _1a = 
    print_string ("1_a: fact(5) = " ^ string_of_int (fact 5) ^ "\n")
(* expected output: 120 *)
let _1b = 
    print_string ("1_b: nb_bit_pos(19) = " ^ string_of_int (nb_bit_pos 19) ^ "\n\n") 
(* expected output: 3 *)
let _2 = 
    print_string ("  2: fibo(10) = " ^ string_of_int (fibo 10) ^ "\n\n") 
(* expected output: 55 *)
let _3a = print_string ("3_a: palindrome(\"abcba\") = " ^ string_of_bool (palindrome "abcba") ^ "\n") 
(* expected output: true *)
let _3b = print_string ("3_b: compare(\"abc\", \"abd\") = " ^ string_of_bool (compare "abc" "abd") ^ "\n")
(* expected output: true *)
let _3c = print_string ("3_c: factor(\"abc\", \"abcaef\") = " ^ string_of_bool (factor "abc" "acabcaef") ^ "\n\n")
(* expected output: true *)

(* let _4 = 
    let (l1, l2) = split [1;2;3;4;5] in
        print_string "4: split([1;2;3;4;5]) = ";
        print_string ("([" ^ String.concat "; " (List.map string_of_int l1) ^ "], ");
        print_string ("[" ^ String.concat "; " (List.map string_of_int l2) ^ "])");
        print_newline ()
expected output: ([1; 2], [3; 4; 5]) *)

let _4 =
    let lst = [5; 3; 8; 1; 2; 9; 4] in
    let sorted = sort lst in
    print_string ("  4: sort([" ^ String.concat "; " (List.map string_of_int lst) ^ "]) = ([" ^ String.concat "; " (List.map string_of_int sorted) ^ "])\n\n")
    
    (* List.iter (fun x -> Printf.printf "%d " x) sorted *)
let _5a = 
    print_string ("5_a: square_sum([1;2;3]) = " ^ string_of_int (square_sum [1;2;3]) ^ "\n") 
(* expected output: 14 *)
let _5b = 
    match find_opt 3 [1;2;3;4;5] with
    | Some v -> print_string ("5_b: find_opt(3, [1;2;3;4;5]) = Some " ^ string_of_int v ^ "\n\n")
    | None -> print_string ("5_b: find_opt(3, [1;2;3;4;5]) = None\n\n")
(* expected output: Some 3 *)

let _6 = 
    print_string ("  6: length of l = " ^ string_of_int (List.length l) ^ "\n");
    print_string ("   : l[-1]       = " ^ string_of_int (List.nth l (1_000_000 - 1)) ^ "\n");
    print_string ("   : rev(l[-1])  = " ^ string_of_int (List.nth (rev l) (1_000_000 - 1)) ^ "\n");
    print_string ("   : rev(l[-1])  = " ^ string_of_int (List.nth (map (fun x -> x+3) l) (1_000_000 - 1)) ^ "\n")

(* expected output: 1000000 *)