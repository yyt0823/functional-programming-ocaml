(* --- Question 1 : partition an int list into two lists of equal sum --- *)
(* --- TODO: test cases --- *)
let partition_cps_tests : (int list * (int list * int list) option) list = [ 
  ([1;2;3;4], Some ([1;4],[2;3]));
  ([], Some ([],[]));
  ([-1;-2;-3;-4], Some ([-1;-4],[-2;-3]))
]

(* --- TODO: implement partition --- *)

let partition_cps (ns : int list) : (int list * int list) option =
  let rec go (ns : int list) (l1: int list) (l2: int list) return fail =
    match ns with 
    |[] -> if sum l1 = sum l2 then return (l1,l2) else fail ()
    |x::xs ->
        go xs (x::l1) l2 return (fun () -> go xs l1 (x::l2) return fail)
    
  in go ns [] [] (fun x -> Some x) (fun () -> None)(* modify to match your extra arguments and continuations! *)

(* --- Question 2: compute the stream of primes using the sieve of Erastothenes --- *)
(* --- TODO: implement primes ---*)
let primes = 
  let nat = from 2 in
  let f n : bool = 
    let rec helper n s = 
      if n = s then true else
      if n mod s = 0 then false else
        helper n (s+1)
    in
    helper n 2
  in
  filter f nat 

(* --- Question 3: OOP and bike counting machine --- *)
(* --- TODO: implement create_new_bike_counting_machine --- *)
let create_new_bike_counting_machine () : bike_counting_machine = 
  let counter = ref 0 in 
  let mean = ref 0. in
  let days = ref 0 in
  { 
    add_bikes = (fun n -> counter := !counter + n);
    end_day = (fun () -> mean :=  (!mean *. (float_of_int !days) +. float_of_int !counter) /. (float_of_int !days +. 1.0);days := !days + 1;
                let c = !counter in counter := 0 ;c
              );
    get_mean_bikes = (fun () -> !mean)
    
   
  }
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  