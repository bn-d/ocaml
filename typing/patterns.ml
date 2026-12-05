(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*          Gabriel Scherer, projet Partout, INRIA Paris-Saclay           *)
(*          Thomas Refis, Jane Street Europe                              *)
(*                                                                        *)
(*   Copyright 2019 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Asttypes
open Types
open Data_types
open Typedtree

(* useful pattern auxiliary functions *)

let omega = {
  pat_desc = Tpat_any;
  pat_loc = Location.none;
  pat_extra = [];
  pat_type = Ctype.none;
  pat_env = Env.empty;
  pat_attributes = [];
}

let rec omegas i =
  if i <= 0 then [] else omega :: omegas (i-1)

let omega_list l = List.map (fun _ -> omega) l

(* Integer and character ranges.

   Constants and intervals of type [int] or [char] are viewed as closed
   ranges [lo, hi] of machine integers. Exhaustiveness checking and match
   compilation need heads that are either equal or disjoint; [cuts] and
   [split] cut a set of ranges at their boundaries into such "elementary"
   ranges, so that no range is ever enumerated value by value. *)
module Numeric = struct
  type kind = Int | Char | Int32 | Int64 | Nativeint

  (* All kinds are represented with [int64] bounds, which can hold any value
     of the (host) integer types. *)
  type range = { kind : kind; lo : int64; hi : int64 }

  let lt a b = Int64.compare a b < 0
  let le a b = Int64.compare a b <= 0

  let min_of = function
    | Int -> Int64.of_int min_int
    | Char -> 0L
    | Int32 -> Int64.of_int32 Int32.min_int
    | Int64 -> Int64.min_int
    | Nativeint -> Int64.of_nativeint Nativeint.min_int

  let max_of = function
    | Int -> Int64.of_int max_int
    | Char -> 255L
    | Int32 -> Int64.of_int32 Int32.max_int
    | Int64 -> Int64.max_int
    | Nativeint -> Int64.of_nativeint Nativeint.max_int

  let of_constants c1 c2 =
    match c1, c2 with
    | Const_int a, Const_int b ->
        Some { kind = Int; lo = Int64.of_int a; hi = Int64.of_int b }
    | Const_char a, Const_char b ->
        Some { kind = Char; lo = Int64.of_int (Char.code a);
               hi = Int64.of_int (Char.code b) }
    | Const_int32 a, Const_int32 b ->
        Some { kind = Int32; lo = Int64.of_int32 a; hi = Int64.of_int32 b }
    | Const_int64 a, Const_int64 b -> Some { kind = Int64; lo = a; hi = b }
    | Const_nativeint a, Const_nativeint b ->
        Some { kind = Nativeint; lo = Int64.of_nativeint a;
               hi = Int64.of_nativeint b }
    | _ -> None

  let of_pat_desc : type k. k pattern_desc -> range option = function
    | Tpat_constant c -> of_constants c c
    | Tpat_interval (c1, c2) -> of_constants c1 c2
    | _ -> None

  let to_constant kind n =
    match kind with
    | Int -> Const_int (Int64.to_int n)
    | Char -> Const_char (Char.chr (Int64.to_int n))
    | Int32 -> Const_int32 (Int64.to_int32 n)
    | Int64 -> Const_int64 n
    | Nativeint -> Const_nativeint (Int64.to_nativeint n)

  let bounds r = (to_constant r.kind r.lo, to_constant r.kind r.hi)

  let is_singleton r = Int64.equal r.lo r.hi

  let overlap r1 r2 = r1.kind = r2.kind && le r1.lo r2.hi && le r2.lo r1.hi

  (* [contains r1 r2]: every value of [r2] is in [r1] *)
  let contains r1 r2 = r1.kind = r2.kind && le r1.lo r2.lo && le r2.hi r1.hi

  let inter r1 r2 =
    if overlap r1 r2 then
      Some { r1 with lo = (if le r1.lo r2.lo then r2.lo else r1.lo);
                     hi = (if le r1.hi r2.hi then r1.hi else r2.hi) }
    else None

  (* sorted start points of the elementary ranges *)
  let cuts ranges =
    List.concat_map
      (fun r -> r.lo :: (if lt r.hi (max_of r.kind) then [Int64.succ r.hi]
                         else []))
      ranges
    |> List.sort_uniq Int64.compare

  (* [split cuts r] cuts [r] at the points of [cuts] *)
  let split cuts r =
    let rec go start = function
      | c :: rest when le c start -> go start rest
      | c :: rest when le c r.hi ->
          { r with lo = start; hi = Int64.pred c } :: go c rest
      | _ -> [ { r with lo = start } ]
    in
    go r.lo cuts

  (* do the (disjoint) ranges cover the whole type? *)
  let covers_all kind ranges =
    let ranges =
      List.sort (fun a b -> Int64.compare a.lo b.lo)
        (List.filter (fun r -> r.kind = kind) ranges)
    in
    let rec go next = function
      | [] -> false
      | r :: rest ->
          if lt next r.lo then false
          else if le (max_of kind) r.hi then true
          else
            let n = Int64.succ r.hi in
            go (if lt next n then n else next) rest
    in
    go (min_of kind) ranges

  (* a value of the given kind outside all [ranges], if any, preferring
     small values *)
  let find_outside kind ranges =
    let ranges = List.filter (fun r -> r.kind = kind) ranges in
    let covered i = List.exists (fun r -> le r.lo i && le i r.hi) ranges in
    let cands =
      0L :: List.concat_map
              (fun r ->
                 (if lt r.hi (max_of kind) then [Int64.succ r.hi] else [])
                 @ (if lt (min_of kind) r.lo then [Int64.pred r.lo] else []))
              ranges
      |> List.filter (fun i -> le (min_of kind) i && le i (max_of kind))
    in
    let nonneg, neg = List.partition (fun i -> le 0L i) cands in
    let nonneg = List.sort_uniq Int64.compare nonneg in
    let neg = List.sort_uniq (fun a b -> Int64.compare b a) neg in
    List.find_opt (fun i -> not (covered i)) (nonneg @ neg)
end

module Non_empty_row = struct
  type 'a t = 'a * Typedtree.pattern list

  let of_initial = function
    | [] -> assert false
    | pat :: patl -> (pat, patl)

  let map_first f (p, patl) = (f p, patl)
end

(* "views" on patterns are polymorphic variants
   that allow to restrict the set of pattern constructors
   statically allowed at a particular place *)

module Simple = struct
  type view = [
    | `Any
    | `Constant of constant
    | `Tuple of (string option * pattern) list
    | `Construct of
        Longident.t loc * constructor_description * pattern list
    | `Variant of label * pattern option * row_desc ref
    | `Record of
        (Longident.t loc * label_description * pattern) list * closed_flag
    | `Array of mutable_flag * pattern list
    | `Lazy of pattern
    | `Interval of constant * constant
  ]

  type pattern = view pattern_data

  let omega = { omega with pat_desc = `Any }
end

module Half_simple = struct
  type view = [
    | Simple.view
    | `Or of pattern * pattern * row_desc option
  ]

  type pattern = view pattern_data
end

module General = struct
  type view = [
    | Half_simple.view
    | `Var of Ident.t * string loc * Uid.t
    | `Alias of pattern * Ident.t * string loc * Uid.t * Types.type_expr
  ]
  type pattern = view pattern_data

  let view_desc = function
    | Tpat_any ->
       `Any
    | Tpat_var (id, str, uid) ->
       `Var (id, str, uid)
    | Tpat_alias (p, id, str, uid, ty) ->
       `Alias (p, id, str, uid, ty)
    | Tpat_constant cst ->
       `Constant cst
    | Tpat_tuple ps ->
       `Tuple ps
    | Tpat_construct (cstr, cstr_descr, args, _) ->
       `Construct (cstr, cstr_descr, args)
    | Tpat_variant (cstr, arg, row_desc) ->
       `Variant (cstr, arg, row_desc)
    | Tpat_record (fields, closed) ->
       `Record (fields, closed)
    | Tpat_array (am,ps) -> `Array (am, ps)
    | Tpat_or (p, q, row_desc) -> `Or (p, q, row_desc)
    | Tpat_lazy p -> `Lazy p
    | Tpat_interval (cst1, cst2) -> `Interval (cst1, cst2)

  let view p : pattern =
    { p with pat_desc = view_desc p.pat_desc }

  let erase_desc = function
    | `Any -> Tpat_any
    | `Var (id, str, uid) -> Tpat_var (id, str, uid)
    | `Alias (p, id, str, uid, ty) -> Tpat_alias (p, id, str, uid, ty)
    | `Constant cst -> Tpat_constant cst
    | `Tuple ps -> Tpat_tuple ps
    | `Construct (cstr, cst_descr, args) ->
       Tpat_construct (cstr, cst_descr, args, None)
    | `Variant (cstr, arg, row_desc) ->
       Tpat_variant (cstr, arg, row_desc)
    | `Record (fields, closed) ->
       Tpat_record (fields, closed)
    | `Array (am, ps) -> Tpat_array (am, ps)
    | `Or (p, q, row_desc) -> Tpat_or (p, q, row_desc)
    | `Lazy p -> Tpat_lazy p
    | `Interval (cst1, cst2) -> Tpat_interval (cst1, cst2)

  let erase p : Typedtree.pattern =
    { p with pat_desc = erase_desc p.pat_desc }

  let rec strip_vars (p : pattern) : Half_simple.pattern =
    match p.pat_desc with
    | `Alias (p, _, _, _, _) -> strip_vars (view p)
    | `Var _ -> { p with pat_desc = `Any }
    | #Half_simple.view as view -> { p with pat_desc = view }
end

(* the head constructor of a simple pattern *)

module Head : sig
  type desc =
    | Any
    | Construct of constructor_description
    | Constant of constant
    | Tuple of string option list
    | Record of label_description list
    | Variant of
        { tag: label; has_arg: bool;
          cstr_row: row_desc ref;
          type_row : unit -> row_desc; }
    | Array of mutable_flag * int
    | Lazy
    | Interval of constant * constant

  type t = desc pattern_data

  val arity : t -> int

  (** [deconstruct p] returns the head of [p] and the list of sub patterns. *)
  val deconstruct : Simple.pattern -> t * pattern list

  (** reconstructs a pattern, putting wildcards as sub-patterns. *)
  val to_omega_pattern : t -> pattern

  val omega : t
end = struct
  type desc =
    | Any
    | Construct of constructor_description
    | Constant of constant
    | Tuple of string option list
    | Record of label_description list
    | Variant of
        { tag: label; has_arg: bool;
          cstr_row: row_desc ref;
          type_row : unit -> row_desc; }
          (* the row of the type may evolve if [close_variant] is called,
             hence the (unit -> ...) delay *)
    | Array of mutable_flag * int
    | Lazy
    | Interval of constant * constant

  type t = desc pattern_data

  let deconstruct (q : Simple.pattern) =
    let deconstruct_desc = function
      | `Any -> Any, []
      | `Constant c -> Constant c, []
      | `Tuple args ->
          Tuple (List.map fst args), (List.map snd args)
      | `Construct (_, c, args) ->
          Construct c, args
      | `Variant (tag, arg, cstr_row) ->
          let has_arg, pats =
            match arg with
            | None -> false, []
            | Some a -> true, [a]
          in
          let type_row () =
            match get_desc (Ctype.expand_head q.pat_env q.pat_type) with
            | Tvariant type_row -> type_row
            | _ -> assert false
          in
          Variant {tag; has_arg; cstr_row; type_row}, pats
      | `Array (am, args) ->
          Array (am, List.length args), args
      | `Record (largs, _) ->
          let lbls = List.map (fun (_,lbl,_) -> lbl) largs in
          let pats = List.map (fun (_,_,pat) -> pat) largs in
          Record lbls, pats
      | `Lazy p ->
          Lazy, [p]
      | `Interval (c1, c2) ->
          (* a singleton interval is a constant *)
          (if c1 = c2 then Constant c1 else Interval (c1, c2)), []
    in
    let desc, pats = deconstruct_desc q.pat_desc in
    { q with pat_desc = desc }, pats

  let arity t =
    match t.pat_desc with
      | Any -> 0
      | Constant _ -> 0
      | Construct c -> c.cstr_arity
      | Tuple l -> List.length l
      | Array (_, n) -> n
      | Record l -> List.length l
      | Variant { has_arg; _ } -> if has_arg then 1 else 0
      | Lazy -> 1
      | Interval _ -> 0

  let to_omega_pattern t =
    let pat_desc =
      let mkloc x = Location.mkloc x t.pat_loc in
      match t.pat_desc with
      | Any -> Tpat_any
      | Lazy -> Tpat_lazy omega
      | Constant c -> Tpat_constant c
      | Tuple lbls ->
          Tpat_tuple (List.map (fun lbl -> lbl, omega) lbls)
      | Array (am, n) -> Tpat_array (am, omegas n)
      | Construct c ->
          let lid_loc = mkloc (Longident.Lident c.cstr_name) in
          Tpat_construct (lid_loc, c, omegas c.cstr_arity, None)
      | Variant { tag; has_arg; cstr_row } ->
          let arg_opt = if has_arg then Some omega else None in
          Tpat_variant (tag, arg_opt, cstr_row)
      | Record lbls ->
          let lst =
            List.map (fun lbl ->
              let lid_loc = mkloc (Longident.Lident lbl.lbl_name) in
              (lid_loc, lbl, omega)
            ) lbls
          in
          Tpat_record (lst, Closed)
      | Interval (c1, c2) -> Tpat_interval (c1, c2)
    in
    { t with
      pat_desc;
      pat_extra = [];
    }

  let omega = { omega with pat_desc = Any }
end
