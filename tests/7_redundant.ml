(* ===== Redundant or imprecise overloads with alternatives ===== *)

(* Alternatives typically come from the encoding of overloaded calls (e.g. in
   Rsem: [ans <- list() ; ans[["a"]] <- x ; ...]). Each alternative may require
   its own substitution of the variables of the parameters, which splits the
   function into several branches. *)

val hom : ('a, 'a) -> ['a*]
val het : ('a, 'b) -> ['a 'b]

val set_a1 : { ;; 'a? } -> 'a -> { ;; 'a? }
val set_a2 : { a: any? ;; `r } -> 'b -> { a: 'b ;; `r }
val set_b1 : { ;; 'a? } -> 'a -> { ;; 'a? }
val set_b2 : { b: any? ;; `r } -> 'b -> { b: 'b ;; `r }
val set_c1 : { ;; 'a? } -> 'a -> { ;; 'a? }
val set_c2 : { c: any? ;; `r } -> 'b -> { c: 'b ;; `r }
val set_a : ({ ;; 'a? } -> 'a -> { ;; 'a? }) & ({ a: any? ;; `r } -> 'b -> { a: 'b ;; `r })
val set_b : ({ ;; 'a? } -> 'a -> { ;; 'a? }) & ({ b: any? ;; `r } -> 'b -> { b: 'b ;; `r })

(* ===== Redundant branches ===== *)

(* The first alternative relates the fields through a fresh variable
   ([x: 'x & 'c ; y: 'y & 'c ; ...]), which yields branches that are only
   instances of the default one.
   Expected: ('a, 'b, 'c) -> { a : 'a ; b : 'b ; c : 'c } *)
let set_fields_alt (x, y, z) =
  let ans = {} in
  let ans = [ set_a1 ans x | set_a2 ans x ] in
  let ans = [ set_b1 ans y | set_b2 ans y ] in
  let ans = [ set_c1 ans z | set_c2 ans z ] in
  ans

(* Not redundant: the second arrow is subsumed by an instance of the first one
   ('b, 'c := 'a), but it is not equivalent to one.
   Expected: (('a, 'b) -> [ 'a 'b ]) & (('c, 'c) -> [ 'c* ]) *)
let pair_alt_hom p = [ hom p | het p ]

(* Each alternative projects [r.x] and refines [r] on its own, which yields
   branches that are the same up to renaming.
   Expected: { x : 'a ..} -> { a : 'a } *)
let set_field_proj r = [ set_a1 {} r.x | set_a2 {} r.x ]

(* Same, with two fields.
   Expected: { x : 'a ; y : 'b ..} -> { a : 'a ; b : 'b } *)
let alt_proj r =
  let ans = {} in
  let ans = [ set_a1 ans r.x | set_a2 ans r.x ] in
  let ans = [ set_b1 ans r.y | set_b2 ans r.y ] in
  ans

(* ===== Competing alternatives ===== *)

(* With a type-case on the parameter (here, from the pattern), the tallying
   solutions are incomparable. The branch explored first must not make the
   branches inside the other one considered covered: a solution is only covered
   by solutions of its node with a result at least as precise, and only the
   branches of type-cases are recorded for the nested intersections
   ([Annot.Domain]). Otherwise the result depends on the order of the
   solutions.
   Expected: ('a, 'b) -> { a : 'a ; b : 'b } *)
let set_fields_inter_pat (x, y) = set_b (set_a {} x) y
let set_fields_inter_ite p =
  if p is (any, any) then set_b (set_a {} (fst p)) (snd p) else 0

(* ===== Coverage by subsumption ===== *)

(* With curried parameters, the common upper bound of [x] and [y] is identified
   with the type of [x], then [y <= 'x] is solved by ['x := 'x | 'y]. The
   environment of this branch contains the one of the default branch (where
   [set_b1] is not used) only by subsumption: it must not be considered to
   cover it ([~refining] in [Annot.Domain.covers]), as it gives a less precise
   result.
   Expected: 'a -> 'b -> { a : 'a ; b : 'b } *)
let set_fields_curried x y =
  let ans = {} in
  let ans = [ set_a1 ans x | set_a2 ans x ] in
  let ans = [ set_b1 ans y | set_b2 ans y ] in
  ans
