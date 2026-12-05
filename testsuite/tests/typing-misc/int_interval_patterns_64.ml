(* TEST
 arch64;
 expect;
*)

(* Full-range integer intervals; the bounds below are the limits of the
   63-bit [int] type, hence this test only runs on 64-bit platforms
   (see int_interval_patterns.ml for portable tests). *)

(* Ranges are never enumerated: very large ranges are fine, and the whole
   range of [int] can be covered. *)

let big = function
  | -4611686018427387904 .. -1 -> "neg"
  | 0 .. 4611686018427387903 -> "nonneg"
[%%expect{|
val big : int -> string = <fun>
|}]

let l = List.map big [min_int; -1; 0; max_int]
[%%expect{|
val l : string list = ["neg"; "neg"; "nonneg"; "nonneg"]
|}]

let almost = function
  | -4611686018427387904 .. -1 -> "neg"
  | 1 .. 4611686018427387903 -> "pos"
[%%expect{|
Lines 1-3, characters 13-37:
1 | .............function
2 |   | -4611686018427387904 .. -1 -> "neg"
3 |   | 1 .. 4611686018427387903 -> "pos"
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "0"

val almost : int -> string = <fun>
|}]
