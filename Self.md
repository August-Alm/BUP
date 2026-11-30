# Self: a dependently typed core for the bottom-up reducer

Status: implemented in Self.fs as `Self.checkDecls`, working on an AST
(there is no parser). The example in section 7 is test 12 in Program.fs.
The rules have no soundness proof.

The goal is a type checker that takes a collection Δ of declarations and
never accepts an invalid one. It may reject or loop on valid input.


## 1. Syntax

```
t, u, A, B, T ::=
    x                  variable
  | c                  global constant
  | ★                  the sort, with ★ : ★
  | Πx:A.B             function type
  | ∀x:A.B             erased function type
  | ιx.T               self type
  | λx.t               abstraction
  | Λx.t               erased abstraction
  | (t u)              application
  | (t {u})            erased application
  | new t              self introduction
  | use t              self elimination
  | let x = t in u     local definition
  | (t : T)            annotation
```

`A → B` abbreviates `Πx:A.B` with `x` not free in `B`.

Compared with the sketch in CONTEXT.md, four forms are new:

* `(t {u})`, `new t` and `use t` make the erased application and the two
  self rules syntax directed. Every rule below is then selected by the
  shape of the term, with no search and no backtracking in the typing
  rules.
* `(t : T)` is the usual annotation of a bidirectional system. Without it
  a term such as `((λx.x) c)` or `let f = λx.x in …` cannot be typed,
  because an abstraction has no inferable type.

The most important consequence is that erasure (section 2) becomes a
function of the syntax alone. All erased bodies can therefore be built
before any type checking starts, which is what allows a constant to be
unfolded while its own declaration is being checked.


## 2. Erasure

Erasure maps a term to a pure term: a λ-term over variables, constants,
★ and the three type formers. Conversion and substitution into types
only ever see erased terms.

```
|x|                = x          (or its definition, if x is let-bound)
|c|                = c
|★|                = ★
|Πx:A.B|           = Πx:|A|.|B|
|∀x:A.B|           = ∀x:|A|.|B|
|ιx.T|             = ιx.|T|
|λx.t|             = λx.|t|
|Λx.t|             = |t|
|(t u)|            = (|t| |u|)
|(t {u})|          = |t|
|new t|            = |t|
|use t|            = |t|
|let x = t in u|   = |u|{x = |t|}
|(t : T)|          = |t|
```

`Λx.t` is only well formed if `x` does not occur in `|t|`, written
`x ∉ FV(|t|)`. This is the side condition of rule [ELam] in section 5.
It holds for every `Λ` in Δ, including those inside types, erased
arguments and annotations. So `Λx.x` is never accepted, while
`Λx.(f {x})` is, because `|(f {x})| = f`.

By the clause for `let`, an occurrence of `x` in a let-bound term counts
only if the let-bound variable itself occurs in the erased body.


## 3. Reduction

On erased terms there are two rules:

```
((λx.p) q)  →  p{x = q}                      (β)
c           →  |t|     if (c : T = t) ∈ Δ    (δ)
```

There is no η rule. `Π`, `∀` and `ι` are not redexes, but their parts may
contain redexes. Two erased terms are convertible, `p ≅ q`, if they have a
common reduct up to renaming of bound variables.

Constants come in two kinds. Write the erased definition of `c` as
`λx1.…λxk.b` with `b` not an abstraction. If `b` is `★`, `Π`, `∀` or `ι`,
then `c` is a *type constant*. Otherwise `c` is a *term constant*: it
computes, and a spine `c a1 … an` with `n ≥ k` is a *call*. `add 3 3` is
a call; `succ 2`, `Nat` and `(List Nat)` are not.

A term constant may not be recursive (section 6). Unfolding calls
therefore never leads back to the same constant.

Four operations are used by the checker:

* `whnfβ(p)` contracts β-redexes in head position until the head is no
  longer a redex. It never unfolds a constant. The result is `★`, a type
  former, an abstraction, or a spine `h a1 … an` whose head `h` is a
  variable or a constant.
* `unfold(p)`, for a spine whose head is a constant `c`, replaces that
  head by `|t|` from Δ and applies `whnfβ` again.
* `eval(p)` is `whnfβ` followed by `unfold` for as long as the result is
  a call. Conversion uses it: calls are evaluated like β-redexes.
* `whnf(p)` is `whnfβ` followed by `unfold` for as long as the head is a
  constant. `p ⇓ w` means `whnf(p) = w`. The typing rules use it.

Type constants and constants with too few arguments are unfolded only in
head position, and only when a rule or a comparison needs to see the
shape underneath.


## 4. Conversion with lazy unfolding

`conv(p, q)` answers yes or no, or does not terminate.

```
conv(p, q):
  if p and q are identical: yes
  p ← whnfβ(p);  q ← whnfβ(q)
  if p and q are identical: yes
  if p and q are remembered as different: no
  if p and q are calls of the same constant:
      if args(p, q) then yes
      else values(p, q), remembering the arguments that failed
  else values(p, q)

values(p, q):
  p ← eval(p);  q ← eval(q)
  case (p, q) of
    (★, ★)                       → yes
    (Πx:A.B, Πy:A'.B')           → conv(A, A') and conv(B, B'{y = x})
    (∀x:A.B, ∀y:A'.B')           → conv(A, A') and conv(B, B'{y = x})
    (ιx.T, ιy.T')                → conv(T, T'{y = x})
    (λx.b, λy.b')                → conv(b, b'{y = x})
    (x a1…an, x a1'…am')         → args(p, q)
    (c a1…an, c a1'…am')         → if args(p, q) then yes
                                    else unfolded(p, q), remembering the
                                         arguments that failed
    otherwise                     → unfolded(p, q)

args(p, q):
  n = m, and conv(ai, ai') for every i, taking the pairs in which both
  ai and ai' are abstractions last. If it fails, the pair (ai, ai') that
  failed is remembered as different until the caller is done.

unfolded(p, q):
  if neither head is a constant: no
  if some pair (p0, q0) is in progress with p ≅0 p0 and q ≅0 q0: no
  otherwise, with (p, q) in progress: unfold each side whose head is a
  constant, and conv again
```

"Identical" means the same variable, the same constant, `★`, or (on the
DAG) the same node. A remembered pair is recognised by identity of both
terms. `≅0` is conversion without δ: the same comparison with every
constant treated as a variable.

Notes:

* Comparing the arguments of equal constants before unfolding is what
  makes recursive type constants workable. `(List Nat)` against
  `(List Nat)` is settled by `conv(Nat, Nat)`, which is settled by
  identity, and `List` is never unfolded.
* Calls are evaluated, so `(add 3 3)` against `(add 3 4)` ends as 6
  against 7. Without this the comparison goes into the case branches of
  the numerals first, and closed computations such as `6·6 = 12·3` are
  not decided in reasonable time.
* The arguments of two calls of the same constant are still compared
  first. When they agree, neither call is evaluated.
* Abstractions are compared last because they are typically case
  branches, and the data arguments usually decide first. This is an
  ordering heuristic.
* Remembering the failed arguments matters for `succ a` against
  `succ b`: unfolding `succ` leads back to `a` against `b`. Without the
  memory a failing comparison of two numerals takes exponential time.
* The check for a pair in progress turns the endless unfolding of two
  different recursive types, such as `Nat` against `Bool`, into a no.
* A "yes" is always justified by β, δ and congruence, so it is sound.
* A "no" is given when both sides are fully unfolded at the head with
  different shapes or different variable heads, by a failed
  subcomparison, or by the check for a pair in progress. Since there is
  no η, `λx.(f x)` and `f` are reported as different.
* The procedure can still diverge; section 9 lists the known ways.


## 5. Typing

### Contexts and judgements

```
Γ ::= ·  |  Γ, x : T  |  Γ, x : T := p
```

`T` is an erased type. An entry with `:= p` is a let-bound variable; in
erased terms it stands for `p`.

```
Γ ⊢ t ⇒ T        t has the inferred type T
Γ ⊢ t ⇐ T        t checks against the given type T
```

The context does not distinguish erased variables. A variable bound by
`Λ` may be used wherever its type fits. Irrelevance is enforced only by
the side condition `x ∉ FV(|t|)` of [ELam]: every occurrence of `x` must
lie in a part that erasure drops, that is, in an erased argument, in the
type of an annotation, or in a let-bound term that is not used.

Comparing erased terms is sound only because of this condition. With it,
no erased term has a variable without a binder, and the result of a
function of type `∀x:A.B` cannot depend on its argument, so dropping the
argument loses nothing. This is argued, not proved.

### Variables, constants, the sort

```
(x : T) ∈ Γ
------------ [Var]
Γ ⊢ x ⇒ T

(c : T = t) ∈ Δ
----------------- [Const]
Γ ⊢ c ⇒ |T|

------------ [Sort]
Γ ⊢ ★ ⇒ ★
```

### Type formers

```
Γ ⊢ A ⇐ ★      Γ, x : |A| ⊢ B ⇐ ★
----------------------------------- [Pi]
Γ ⊢ Πx:A.B ⇒ ★

Γ ⊢ A ⇐ ★      Γ, x : |A| ⊢ B ⇐ ★
----------------------------------- [All]
Γ ⊢ ∀x:A.B ⇒ ★

Γ, x : ιx.|T| ⊢ T ⇐ ★
---------------------- [Self]
Γ ⊢ ιx.T ⇒ ★
```

`∀x:A.B` places no restriction on how `x` occurs in `B`. The restriction
is on the functions of that type. One consequence is that a type family
cannot depend on a `∀` argument: its indices must be taken by `Π`.

### Functions

```
U ⇓ Πx:A.B      Γ, x : A ⊢ t ⇐ B
---------------------------------- [Lam]
Γ ⊢ λx.t ⇐ U

U ⇓ ∀x:A.B      Γ, x : A ⊢ t ⇐ B      x ∉ FV(|t|)
--------------------------------------------------- [ELam]
Γ ⊢ Λx.t ⇐ U

Γ ⊢ t ⇒ S      S ⇓ Πx:A.B      Γ ⊢ u ⇐ A
------------------------------------------ [App]
Γ ⊢ (t u) ⇒ B{x = |u|}

Γ ⊢ t ⇒ S      S ⇓ ∀x:A.B      Γ ⊢ u ⇐ A
------------------------------------------ [EApp]
Γ ⊢ (t {u}) ⇒ B{x = |u|}
```

[Lam] and [ELam] differ in the type former and in the side condition.
[App] and [EApp] differ in the type former and in the erasure of the
term, `(|t| |u|)` against `|t|`.

In [Lam] and [ELam] the bound variable of the type is renamed to that of
the abstraction. It is an error to check `λ` against `∀`, `Λ` against
`Π`, to apply a `∀`-typed term with `(t u)`, or a `Π`-typed term with
`(t {u})`.

### Self types

```
U ⇓ ιx.T      Γ ⊢ t ⇐ T{x = |t|}
---------------------------------- [New]
Γ ⊢ new t ⇐ U

Γ ⊢ t ⇒ S      S ⇓ ιx.T
------------------------- [Use]
Γ ⊢ use t ⇒ T{x = |t|}
```

These are SelfGen and SelfInst. `new` and `use` leave no trace after
erasure: `|new t| = |use t| = |t|`.

### Let, annotation, change of direction

```
Γ ⊢ t ⇒ T      Γ, x : T := |t| ⊢ u ⇐ U
---------------------------------------- [LetCheck]
Γ ⊢ let x = t in u ⇐ U

Γ ⊢ t ⇒ T      Γ, x : T := |t| ⊢ u ⇒ U
---------------------------------------- [LetInfer]
Γ ⊢ let x = t in u ⇒ U{x = |t|}

Γ ⊢ T ⇐ ★      Γ ⊢ t ⇐ |T|
---------------------------- [Ann]
Γ ⊢ (t : T) ⇒ |T|

Γ ⊢ t ⇒ S      conv(S, U) = yes
-------------------------------- [Switch]
Γ ⊢ t ⇐ U
```

### Which rule applies

| Term | Checked against a type | Inferred |
|---|---|---|
| `λx.t` | [Lam] | error |
| `Λx.t` | [ELam] | error |
| `new t` | [New] | error |
| `let x = t in u` | [LetCheck] | [LetInfer] |
| `x`, `c`, `★`, `Π`, `∀`, `ι`, `(t u)`, `(t {u})`, `use t`, `(t : T)` | [Switch] | their own rule |


## 6. Declarations

Δ is a set of declarations `c : T = t`. Constants may refer to each other
in types and in bodies, with one restriction:

> A term constant may not occur in its own erased definition, neither
> directly nor through the erased definitions of other term constants.

Type constants may be recursive. So the body of `Nat` may mention `Nat`,
`succ` and `zero`, and `succ` may have the type `Πn:Nat.Nat`, because a
declared type is not part of the erased definition. But `add` may not
call `add`, and `even` and `odd` may not call each other. Recursive
functions are written by structural recursion on data (section 7).

1. Erase every type and body: `|T|` and `|t|` for every declaration, and
   check the side condition of [ELam] for every `Λ` in Δ. Then sort the
   constants into term and type constants (section 3) and check the
   restriction above. None of this needs typing.
2. For every declaration, check `· ⊢ T ⇐ ★`.
3. For every declaration, check `· ⊢ t ⇐ |T|`.

During steps 2 and 3 every constant of Δ is available through [Const] and
may be unfolded by conversion, including constants not yet checked and
the constant being checked. Δ is accepted only if every check in steps 2
and 3 succeeds.


## 7. Example

```
Nat : ★ =
  ιn. ∀P : (Πm:Nat.★).
      Πs : (Πk:Nat.(P (succ k))).
      Πz : (P zero).
      (P n)

zero : Nat          = new ΛP.λs.λz.z
succ : Πn:Nat.Nat   = λn.new ΛP.λs.λz.(s n)
pred : Πn:Nat.Nat   = λn.((((use n) {λm.Nat}) λk.k) zero)
```

Erased bodies:

```
|zero| = λs.λz.z
|succ| = λn.λs.λz.(s n)
|pred| = λn.((n λk.k) zero)
```

How the interesting steps go:

* **`Nat`.** [Self] gives `n` the type `ιn.…`, which is the erased body
  of `Nat` itself. `(P n)` needs `n ⇐ Nat`, and `conv(ιn.…, Nat)`
  succeeds by unfolding `Nat` once.
* **`zero`.** [New] unfolds `Nat` to its `ι` and checks `ΛP.λs.λz.z`
  against the body with `n` replaced by `λs.λz.z`. At the end
  `z ⇒ (P zero)` must match `(P λs.λz.z)`; the arguments differ in shape,
  `zero` is a constant, so it is unfolded and the two agree.
* **`succ`.** The same, ending in `conv((P (succ n)), (P λs.λz.(s n)))`:
  `succ` is unfolded and one β step gives `λs.λz.(s n)`.
* **`pred`.** `use n` infers the body of `Nat` with the self variable
  replaced by `n`. The erased argument `λm.Nat` is checked against
  `Πm:Nat.★` and then dropped.
  The remaining comparisons are of the form
  `conv(Nat, ((λm.Nat) q))`, each settled by one β step.

The side condition of [ELam] holds for both `ΛP`: `P` does not occur in
`λs.λz.z` or in `λs.λz.(s n)`.

### Structural recursion

The `Nat` above gives case analysis only: its successor case receives
the predecessor `k`. Since term constants may not be recursive, a
function such as addition needs a `Nat` whose successor case also
receives the result `r` for the predecessor (a Parigot encoding):

```
Nat  : ★ =
  ιn. ∀P : (Πm:Nat.★).
      Πs : (Πk:Nat. Πr:(P k). (P (succ k))).
      Πz : (P zero).
      (P n)

zero : Nat                = new ΛP.λs.λz.z
succ : Πn:Nat.Nat         = λn.new ΛP.λs.λz.((s n) ((((use n) {P}) s) z))
pred : Πn:Nat.Nat         = λn.((((use n) {λx.Nat}) λk.λr.k) zero)
add  : Πm:Nat.Πn:Nat.Nat  = λm.λn.((((use m) {λx.Nat}) λk.λr.(succ r)) n)
mul  : Πm:Nat.Πn:Nat.Nat  = λm.λn.((((use m) {λx.Nat}) λk.λr.((add n) r)) zero)
fact : Πn:Nat.Nat         = λn.((((use n) {λx.Nat}) λk.λr.((mul (succ k)) r)) (succ zero))
```

```
|succ| = λn.λs.λz.((s n) ((n s) z))
|add|  = λm.λn.((m λk.λr.(succ r)) n)
```

No term constant refers to itself: the recursion comes from the numeral,
which hands its successor case both `n` and the result for `n`. With a
motive that depends on the number, the same `use` is induction. For
instance `Πn:Nat. Eq Nat (add n zero) n` is proved by `use n` with the
motive `λm. Eq Nat (add m zero) m`. These declarations and that proof
are test 13 in Program.fs.


## 8. On the DAG

This is how Self.fs represents erased terms. The reducer itself is
unchanged: Self.fs calls its `reduce` and `freeNode`.

* **Flavour.** The name word of a single block holds, in its low three
  bits, what the block is: `λ`, the binder of a `Π`, the binder of a
  `∀`, `ι`, a constant, or `★`. Upcopy copies the word as it is.
* **Atoms.** A constant and `★` are each the leaf of a block of their
  own that is never bound. They have a parents list like any variable,
  so the reducer needs no special case for them.
* **Function types.** `Πx:A.B` is an ordinary branch whose left child is
  `A` and whose right child is a single with the `Π`-binder flavour.
  `∀x:A.B` is the same with the `∀`-binder flavour. Such a branch is
  told from an application by the flavour of its right child, and is
  never treated as a redex.
* **Self types.** `ιx.T` is a single of flavour `ι`.
* **Substitution.** `B{x = p}` and `T{x = p}` are one β step on the
  binder single applied to `p`. The single remains referenced by its
  owner, so the copying case of `reduce` is used and the type survives.
* **Building.** Step 1 of section 6 builds `|T|` and `|t|` of every
  declaration. The typing pass builds the erasure of every subterm once
  more, bottom-up and over the variables of the context, because the
  rules substitute erasures of open subterms into types. The block of a
  `λ` or `Π` variable becomes the binder once its body is done. [Self]
  and [New] need an erasure before the subterm is checked and build it
  directly from the syntax.
* **Side condition.** It is checked on the syntax in step 1. When the
  scope of a `Λ` variable ends, its leaf must have no parents; anything
  else is reported as an internal error.
* **Recursion.** The restriction of section 6 is checked in step 1 by
  collecting the constants that occur in each erased definition and
  looking for a cycle among the term constants.
* **Conversion.** Identity is pointer equality. Two binders are compared
  by instantiating both bodies with one fresh variable. Weak head
  β-reduction is done in place, so its result is shared by every later
  comparison. Unfolding copies the spine and puts the shared definition
  at its head, so the original stays folded for its other parents; the
  value of a call is therefore not shared between comparisons. The
  number of leading `λ` of each definition, and whether it computes, are
  read off its DAG in step 1. Remembered pairs and pairs in progress are
  kept on two stacks of holders.
* **Roots.** Every node the checker keeps across a reduction (context
  types, expected types, erased terms) is the child of a holder block,
  as with `holdRoot`, and is read from the holder again afterwards. A
  held term never has a bound variable free, so upcopy never reaches a
  holder.
* **Evaluation.** The weak-head evaluator is in Self.fs. The existing
  `normalise` reduces function bodies before applying them and is not
  used.


## 9. Limits and open points

* No η.
* Term constants give structural recursion only (section 7).
* Conversion can still diverge, though no longer through recursive term
  constants. The known remaining sources are types that are not
  positive (next point) and `★ : ★`. Self.fs then recurses or loops; a
  deep recursion ends in a stack overflow.
* Type constants may be recursive without restriction; there is no
  positivity check. `D : ★ = Πx:D.D` makes `λx.(x x)` typeable, and with
  it terms that do not terminate.
* Numerals of section 7 must stay folded. `succ a` against `succ b` is
  compared through `a` and `b`, in linear time. If `(succ k)` is
  evaluated to its abstraction instead, the predecessor occurs twice in
  it and checking takes exponential time. Measured with a `succ` whose
  body is wrapped in an identity function: `n + 0 = n` for the numeral
  22 took 6 s, against 0.3 ms with `succ` as in section 7.
* A no from the check for a pair in progress is safe, but it is not
  known whether it can reject two terms that are convertible.
* Comparing abstractions last is a heuristic.
* `★ : ★` makes the calculus inconsistent as a logic.
* Soundness of comparing erased terms rests on the side condition of
  [ELam] (section 5). No soundness proof is given.
* `new`, `use` and the braces could later be inserted by an elaboration
  layer, leaving this as the checked core.
