(* 1. Meaning of Life *)
(* hitchhiker: returns true if 42 is in the list, otherwise false *)
fun hitchhiker [] = false
  | hitchhiker (head :: rest) = 
    if head = 42 then true 
    else hitchhiker rest; (* Recursive call on the rest of the list *)

(* 2. Every Other Element *)
(* everyother: skips the 1st element, keeps the 2nd, and recurses *)
fun everyother [] = []
  | everyother [head] = [] (* If only one element left, no second element exists *)
  | everyother (first :: second :: rest) = 
    second :: everyother rest; (* Keep 'second', skip 'first', recurse on 'rest' *)

(* 3. Goldbach's Conjecture *)
(* Helper: checks if a number is prime using recursion *)
fun is_prime (n, d) =
    if d * d > n then true
    else if n mod d = 0 then false
    else is_prime (n, d + 1);

(* Helper: finds two primes that sum to n *)
fun find_pair (n, p) =
    if is_prime (p, 2) andalso is_prime (n - p, 2) then
        print (Int.toString(p) ^ " + " ^ Int.toString(n - p) ^ " = " ^ Int.toString(n) ^ "\n")
    else
        find_pair (n, p + 1);

(* Main goldbach function with error checking *)
fun goldbach n =
    if n <= 2 orelse n mod 2 <> 0 then
        print "Error: Input must be even and greater than 2\n"
    else
        find_pair (n, 2);

(* --- Testing --- *)
hitchhiker [1, 2, 42, 4];
everyother [3, 5, 7, 11, 13, 17, 19, 29, 31, 41, 43];
goldbach 28;