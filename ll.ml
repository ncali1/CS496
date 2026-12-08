(* Mutable Fields in Records 
   An example - Linked Lists
   22 March 2023
*)


type 'a node = { mutable data: 'a;
                 mutable next: 'a node option}

type 'a ll = { mutable head:'a node option;
               mutable size:int}

let ex1: int ll = { head = None;
                    size = 0}

let ex2: int ll =
  { head = Some { data=1; next=None};
    size = 1 }

let add_first : 'a ll -> 'a -> unit =
  fun ll e ->
  ll.head <- Some {data=e; next= ll.head};
  ll.size <- ll.size+1

let rec map =
  fun f ll ->
  let rec helper no = 
    match no with 
    | None -> ()
    | Some n -> 
      n.data <- f(n.data);
      helper (n.next)
    in helper ll.head

(* Data at position n (0-based) *)
let nth =
  fun ll n ->
  let rec helper no i =
    match no with
    | None -> failwith "nth: index out of bounds"
    | Some nd -> if i = 0 then nd.data else helper nd.next (i - 1)
  in
  if n < 0 then failwith "nth: index out of bounds" else helper ll.head n

(* Data in the last node *)
let last =
  fun ll ->
  let rec helper nd =
    match nd.next with
    | None -> nd.data
    | Some n -> helper n
  in
  match ll.head with
  | None -> failwith "last: empty list"
  | Some nd -> helper nd

let rec append =
  fun ll1 ll2 ->
  let rec helper aa = 
    match aa with
    | None -> ()
    | Some n -> 
      if n.next = None 
      then n.next <- ll2.head
      else helper n.next
  in 
  begin 
    if ll1.size = 0
    then ll1.head <- ll2.head
    else helper ll1.head;
  ll1.size <- ll1.size+ll2.size
  end





let string_of_ll =
  fun ll to_string ->
  let rec helper no =
    match no with
    | None -> []
    | Some n -> to_string n.data :: helper n.next
  in "[" ^ String.concat ";" (helper ll.head) ^ "]"
    
