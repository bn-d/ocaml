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

(* int32, int64 and nativeint intervals *)

let i32 = function -2147483648l .. -1l -> "neg" | 0l .. 2147483647l -> "nonneg"
let i64 = function
  | -9223372036854775808L .. -1L -> "neg"
  | 0L .. 9223372036854775807L -> "nonneg"
let nat = function 1n .. 5n -> 1 | 4n .. 9n -> 2 | _ -> 0
[%%expect{|
val i32 : int32 -> string = <fun>
val i64 : int64 -> string = <fun>
val nat : nativeint -> int = <fun>
|}]

let l = [i32 Int32.min_int; i32 (-1l); i32 0l; i32 Int32.max_int;
         i64 Int64.min_int; i64 0L; i64 Int64.max_int;
         string_of_int (nat 0n); string_of_int (nat 5n);
         string_of_int (nat 6n); string_of_int (nat 10n)]
[%%expect{|
val l : string list =
  ["neg"; "neg"; "nonneg"; "nonneg"; "neg"; "nonneg"; "nonneg"; "0"; "1";
   "2"; "0"]
|}]

let almost64 = function
  | -9223372036854775808L .. -1L -> "neg"
  | 1L .. 9223372036854775807L -> "pos"
[%%expect{|
Lines 1-3, characters 15-39:
1 | ...............function
2 |   | -9223372036854775808L .. -1L -> "neg"
3 |   | 1L .. 9223372036854775807L -> "pos"
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "0L"

val almost64 : int64 -> string = <fun>
|}]

let mixed_kinds = function 1l .. 3L -> 0 | _ -> 1
[%%expect{|
Line 1, characters 33-35:
1 | let mixed_kinds = function 1l .. 3L -> 0 | _ -> 1
                                     ^^
Error: Only character and integer intervals are supported in patterns.
|}]

(* Errors *)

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

(* Overlapping ranges: the first matching case wins *)

let overlap = function
  | 1 .. 10 -> "a"
  | 5 -> "b"
  | 3 .. 7 -> "c"
  | 8 .. 20 -> "d"
  | _ -> "z"
[%%expect{|
Line 3, characters 4-5:
3 |   | 5 -> "b"
        ^
Warning 11 [redundant-case]: this match case is unused.

Line 4, characters 4-10:
4 |   | 3 .. 7 -> "c"
        ^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val overlap : int -> string = <fun>
|}]

let l = List.map overlap [0; 1; 5; 10; 11; 20; 21]
[%%expect{|
val l : string list = ["z"; "a"; "a"; "a"; "d"; "d"; "z"]
|}]

(* Characters use the same machinery *)

let char_class = function
  | 'a' .. 'f' -> 1
  | 'd' .. 'k' -> 2
  | '0' .. '9' -> 3
  | 'z' | 'x' -> 4
  | _ -> 0
[%%expect{|
val char_class : char -> int = <fun>
|}]

let l = List.map char_class ['a'; 'f'; 'g'; 'k'; 'l'; '5'; 'x'; 'z'; '~']
[%%expect{|
val l : int list = [1; 1; 2; 2; 0; 3; 4; 4; 0]
|}]

let all_chars = function '\000' .. '\127' -> 0 | '\128' .. '\255' -> 1
[%%expect{|
val all_chars : char -> int = <fun>
|}]

let missing_char = function 'a' .. 'z' -> 0
[%%expect{|
Line 1, characters 19-43:
1 | let missing_char = function 'a' .. 'z' -> 0
                       ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "'A'"

val missing_char : char -> int = <fun>
|}]

(* Ranges inside tuples, with guards and or-patterns *)

let tuple = function
  | (1 .. 3 as x), 0 .. 1 -> x
  | (1 .. 3), _ -> -1
  | _, (5 .. 6 | 9) -> 100
  | _ -> 0
[%%expect{|
val tuple : int * int -> int = <fun>
|}]

let l = List.map tuple [2, 0; 2, 9; 7, 5; 7, 9; 7, 7]
[%%expect{|
val l : int list = [2; -1; 100; 100; 0]
|}]

let guard x = match x with
  | 1 .. 10 when x mod 2 = 0 -> "even"
  | 1 .. 10 -> "odd"
  | _ -> "out"
[%%expect{|
val guard : int -> string = <fun>
|}]

let nonexh_pair = function
  | (1 .. 3, true) -> 0
  | (_, false) -> 1
[%%expect{|
Lines 1-3, characters 18-19:
1 | ..................function
2 |   | (1 .. 3, true) -> 0
3 |   | (_, false) -> 1
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(0, true)"

val nonexh_pair : int * bool -> int = <fun>
|}]

(* Errors *)

let mixed = function 1 .. 'a' -> 0 | _ -> 1
[%%expect{|
Line 1, characters 26-29:
1 | let mixed = function 1 .. 'a' -> 0 | _ -> 1
                              ^^^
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
