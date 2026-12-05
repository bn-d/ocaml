(* TEST
 expect;
*)

(* Integer intervals [lo .. hi] are inclusive on both ends. *)

let f = function
  | 1 .. 4 -> "low"
  | 5 .. 9 -> "mid"
  | -3 .. 0 -> "neg"
  | _ -> "other"
[%%expect{|
val f : int -> string = <fun>
|}]

let l = List.map f [-4; -3; 0; 1; 4; 5; 9; 10]
[%%expect{|
val l : string list =
  ["other"; "neg"; "neg"; "low"; "low"; "mid"; "mid"; "other"]
|}]

(* Exhaustiveness and redundancy *)

let non_exhaustive = function 1 .. 4 -> 0
[%%expect{|
Line 1, characters 21-41:
1 | let non_exhaustive = function 1 .. 4 -> 0
                         ^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "0"

val non_exhaustive : int -> int = <fun>
|}]

let redundant = function 1 .. 4 -> 0 | 2 .. 3 -> 1 | _ -> 2
[%%expect{|
Line 1, characters 39-45:
1 | let redundant = function 1 .. 4 -> 0 | 2 .. 3 -> 1 | _ -> 2
                                           ^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val redundant : int -> int = <fun>
|}]

(* Bounds may be given in either order, and may be nested *)

let nested = function Some (4 .. 1) -> 1 | Some _ -> 2 | None -> 3
[%%expect{|
val nested : int option -> int = <fun>
|}]

(* Errors *)

let too_big = function 1 .. 5000 -> 0 | _ -> 1
[%%expect{|
Line 1, characters 23-32:
1 | let too_big = function 1 .. 5000 -> 0 | _ -> 1
                           ^^^^^^^^^
Error: Integer intervals in patterns may contain at most 1024 values.
|}]

let mixed = function 1 .. 'a' -> 0 | _ -> 1
[%%expect{|
Line 1, characters 21-22:
1 | let mixed = function 1 .. 'a' -> 0 | _ -> 1
                         ^
Error: Only character and integer intervals are supported in patterns.
|}]

let wrong_type = function 1 .. 3 -> 0 | _ -> 1
let _ = wrong_type "x"
[%%expect{|
val wrong_type : int -> int = <fun>
Line 2, characters 19-22:
2 | let _ = wrong_type "x"
                       ^^^
Error: This constant has type "string" but an expression was expected of type
         "int"
|}]
