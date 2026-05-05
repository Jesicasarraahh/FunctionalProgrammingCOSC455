(* Task2 : Binary Addition & Subtraction *)
(* Since binary math happens from right-to-left, but SML works on the 'head' (left side), 
we need to flip the list around first to make it easy. *)
(*base case*)
(* we start with an empty list so theres nothing left to flip we just return 
an empty list which basically tells the recursion to stop *)
fun reverse [] = []
(* matching patterns *)
(* head is the very first item and rest is everything else *)
(* we recursively call reverse on the rest of the list
once that is flipped we use the @ append to put the head
on the very end of it *)
  | reverse (head :: rest) = (reverse rest) @ [head];

(* 2. Helper: Convert binary integers (0,1) to Booleans (false, true) *)
(* transforms our list of 1s and 0s into true/false values *)
(* if list is empty there is nothing left to translate so we return an empty list *)
fun to_bool_list [] = []
(* we take teh head *)
(* We check the head and if it's a 1, we turn it into true
 if it's anything else (a 0), we turn it into false *)
(* We use the '::' (cons) operator to attach that new true/false 
 value to the front of the list *)
(* We then call 'to_bool_list' on the 'rest' of the list so it can 
translate the next number*)
  | to_bool_list (head :: rest) = 
    (if head = 1 then true else false) :: to_bool_list rest;

(* 3. Helper: Convert Booleans back to binary integers for the final output *)
fun to_int_list [] = []
  | to_int_list (head :: rest) = 
    (if head = true then 1 else 0) :: to_int_list rest;

(* 4. finishBinaryAdd: Handles remaining bits and carry if one list is shorter *)
(* This function is for when one list runs out of numbers but the other one 
still has bits left to process. We have to keep adding the carry bit 
to the remaining part of the longer list *)
(* base case we are the end of both lists *)
(* if there's still a carry left over 
like 1+1 at the very last step, 
we have to add a final true to the list if not we return an empty list *)
fun finishBinaryAdd ([], carry) = if carry then [true] else []
  | finishBinaryAdd (head :: rest, carry) =
    let 
  (* sum is the current bit we are calculating *)
  (* add a bit and a carry, the result is only 'true' if they are different 
  (one is true and one is false)
  We use <>to represent XOR logic *)
  (* XOR sum is 1 if only one is true *)
  (* AND carry if when both is true *)
        val sum = (head <> carry)   
  (* 'next_carry' tells  if we need to carry a '1' over to the next place. 
   This happens if both the current bit (head) and the carry bit 
   are true *)
        val next_carry = (head andalso carry)  
    in 
    (* basically finishing up the next ones *)
        sum :: finishBinaryAdd(rest, next_carry)
    end;

(* 5. doBinaryAddition: The core recursive addition logic using Boolean logic *)
(* Base Case: If both lists are empty, we just check if there's one last carry to add. *)
fun doBinaryAddition ([], [], carry) = if carry then [true] else []
  | doBinaryAddition (list1, [], carry) = finishBinaryAdd(list1, carry)
  | doBinaryAddition ([], list2, carry) = finishBinaryAdd(list2, carry)
  | doBinaryAddition (h1 :: t1, h2 :: t2, carry) =
    let
        (* Sum bit is true if an odd number of inputs are true *)
        val sum = (h1 <> h2) <> carry 
        (* Carry is true if at least two inputs are true *)
        val next_carry = (h1 andalso h2) orelse (h1 andalso carry) orelse (h2 andalso carry)
    in
    (* putting the sum bit in the list and recursing on the tails t1 and t2 with new carry *)
        sum :: doBinaryAddition(t1, t2, next_carry)
    end;

(* 6. binaryAddition *)
(* preparing data and running addition *)
(* first reverse list and then turn them into boolean *)
fun binaryAddition (L1, L2) =
    let
        val revL1 = to_bool_list(reverse L1)
        val revL2 = to_bool_list(reverse L2)
        (* starting the addition with the reversed lists and a carry of 'false' (0) *)
        val result = doBinaryAddition(revL1, revL2, false)
    in
        (* turning the Booleans back to Ints and reverse it one last time *)
        reverse(to_int_list(result))
    end;

(* 7. binarySubtraction: Uses Two's Complement logic *)
(* Note: A - B is the same as A + (NOT B + 1) *)
fun invert [] = []
  | invert (head :: rest) = (1 - head) :: invert rest;

fun binarySubtraction (L1, L2) =
    let
    (* Flip all the bits of the second list *)
        val invertedL2 = invert L2
        (* To get Two's Complement, we add 1 to the inverted list *)
        val twosComplementL2 = binaryAddition(invertedL2, [1])
        (* adding the first list to this new negative-style list *)
        val result = binaryAddition(L1, twosComplementL2)
    in
        result 
    end;


binaryAddition([1,1,1,1,0], [1,0,1,1]); (* Should be [1,0,1,0,0,1] *)
binarySubtraction([1,0,1,1,1,1], [1,0,1,1,0]); 
