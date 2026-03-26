(* SECTION 1 *)

(*  Question 1.1 *)
let repeat (x : 'a) : 'a stream = 
  let rec helper x =
    {head = x; tail = Susp (fun () -> helper x)}
  in helper x

(* Question 1.2 *)
let rec filter (f : 'a -> bool) (s : 'a stream) : 'a stream =
  if f s.head then 
    { head = s.head; tail = Susp (fun () -> filter f (let Susp x = s.tail in x ()))}
  else 
    filter f (let Susp x = s.tail in x ())

(* Question 1.3 *)
let rec lucas1 = {
  head = 2;
  tail = Susp (fun () -> lucas2)
}
and lucas2 = {
  head = 1;
  tail = Susp (fun () -> zip_with ( + ) lucas1 (force lucas1.tail))
}



(* Question 1.4 *)
let unfold (f : 'a -> 'b * 'a) (seed : 'a) : 'b stream =
  let pair_stream = iterate (fun (_, next_seed) -> f next_seed) (f seed) in
  map (fun (value, _) -> value) pair_stream
  
(* Question 1.5 *)
let unfold_lucas : int stream = 
  unfold (fun (a, b) -> (a, (b, a + b))) (2, 1) 
(* SECTION 2 *)

(* Question 2.1 *)
let rec scale (s1 : int stream) (n : int) : int stream = 
  map (fun x -> x * n) s1


(* Question 2.2 *)
let rec s = { head = 1;
              tail = Susp (fun () ->
                  let s2 = scale s 2 in
                  let s3 = scale s 3 in
                  let s5 = scale s 5 in
                  merge (merge s2 s3) s5) }