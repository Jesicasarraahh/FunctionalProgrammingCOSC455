(* 1. Meaning of Life *)
(*function called hitchhiker looking for number 42 in the list*)
fun hitchhiker [] = false
(* base case : we go through the full list, and if we cannot find 42, we return FALSE *)
  | hitchhiker (head :: rest) = 
  (* we take the first item of the list (head) *)
  (* and if it's 42, we return a true and its DONE 
  if 42 not yet found we go on for the next items (rest) or remaining items, doing the same matching thing *)
    if head = 42 then true 
    else hitchhiker rest; 

(* 2. Every Other Element *)
(* helping pick the 2nd 4th and 6th items *)
fun everyother [] = []
(* base case
if list is empty no other elements to return
if only 1 element is left we cant take a second one we have to return an empty list *)
  | everyother [head] = [] 
  (* 'first' is the 1st/3rd/5th element which we skip, and 'second' is the 
  2nd/4th/6th which we keep *)
  | everyother (first :: second :: rest) = 
    second :: everyother rest; (* Keep 'second', skip 'first', recurse on 'rest' *)

(* 3. Goldbach's Conjecture *)
(* checks if a number is prime usinhg recursion
this is a helper function to make it easier with the math *)
fun is_prime (n, d) =
    if d * d > n then true
    (* if it divides evenly then it is not a prime *)
    else if n mod d = 0 then false
    (* keep checking next *)
    else is_prime (n, d + 1);

(* another helper to find the two specific primes that add up to our number *)
fun find_pair (n, p) =
(* checking if p is prime
then checking if p-n is also prime
if both are prime we print
if they are not then we keep on checking next *)
    if is_prime (p, 2) andalso is_prime (n - p, 2) then
        print (Int.toString(p) ^ " + " ^ Int.toString(n - p) ^ " = " ^ Int.toString(n) ^ "\n")
    else
        find_pair (n, p + 1);


fun goldbach n =
    if n <= 2 orelse n mod 2 <> 0 then
        print "Error: Input must be even and greater than 2\n"
    else
        find_pair (n, 2);


hitchhiker [1, 2, 42, 4];
everyother [3, 5, 7, 11, 13, 17, 19, 29, 31, 41, 43];
goldbach 28;
