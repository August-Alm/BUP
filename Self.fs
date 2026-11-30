namespace BUP

// A type checker for the calculus specified in Self.md.
module Self =

  open System.Collections.Generic
  open System.Text
  open Memory
  open Upcopy

  type Term =
    | Var of string
    | Const of string
    | Star
    | Pi of string * Term * Term      // Πx:A.B
    | All of string * Term * Term     // ∀x:A.B
    | Iota of string * Term           // ιx.T
    | Lam of string * Term            // λx.t
    | ELam of string * Term           // Λx.t
    | App of Term * Term              // (t u)
    | EApp of Term * Term             // (t {u})
    | New of Term
    | Use of Term
    | Let of string * Term * Term     // let x = t in u
    | Ann of Term * Term              // (t : T)

  type Decl = { Name : string; Type : Term; Body : Term }

  exception TypeError of string

  let private reject (msg : string) : 'a = raise (TypeError msg)


  (* ***** The side condition of [ELam] ***** *)

  // The free variables of |t|. Fails if some Λx.u inside t has x free in |u|.
  let rec private erasedVars (t : Term) : Set<string> =
    match t with
    | Var x -> Set.singleton x
    | Const _ | Star -> Set.empty
    | Pi (x, a, b) | All (x, a, b) ->
      Set.union (erasedVars a) (Set.remove x (erasedVars b))
    | Iota (x, u) | Lam (x, u) -> Set.remove x (erasedVars u)
    | ELam (x, u) ->
      let vs = erasedVars u
      if Set.contains x vs then
        reject $"Λ{x}: {x} occurs in the erasure of the body."
      vs
    | App (u, w) -> Set.union (erasedVars u) (erasedVars w)
    | EApp (u, w) | Ann (u, w) -> erasedVars w |> ignore; erasedVars u
    | New u | Use u -> erasedVars u
    | Let (x, u, w) ->
      let vu = erasedVars u
      let vw = erasedVars w
      if Set.contains x vw then Set.union vu (Set.remove x vw) else vw


  (* ***** Erased terms as DAGs ***** *)

  // What a single block is, kept in the low three bits of its name word.
  // A branch whose right child is a PI or ALL single is a Π or ∀ type.
  type private Flavour =
    | LAM = 0     // λ, or a free variable
    | PI = 1      // the binder of a Π
    | ALL = 2     // the binder of a ∀
    | SELF = 3    // ι
    | CONST = 4   // a constant: only the leaf of the block is used
    | STAR = 5    // ★: only the leaf of the block is used

  let inline private word (id : int) (fl : Flavour) = (id <<< 3) ||| int fl

  let inline private leafFlavour (l : Leaf) =
    toEnum<Flavour> (getLeafNameId l &&& 7)

  // A name id, or for a constant its index among the declarations.
  let inline private leafIndex (l : Leaf) = getLeafNameId l >>> 3

  let inline private flavour (s : Single) = leafFlavour (getLeaf s)

  let inline private leafOf (s : Single) = mkNode (getLeaf s)

  let private newBlock (w : int) : Single =
    let s = allocSingle ()
    setLeafNameId (getLeaf s) w
    s

  let inline private connectChild (s : Single) (ch : Node) =
    setChild s ch
    addToParents (getChildUplink s) ch

  let private newBranch (lch : Node) (rch : Node) : Node =
    let b = allocBranch ()
    setLChild b lch
    addToParents (getLChildUplink b) lch
    setRChild b rch
    addToParents (getRChildUplink b) rch
    mkNode b

  type private Shape =
    | NEUTRAL = 0   // a leaf or an application
    | LAM = 1
    | SELF = 2
    | PI = 3
    | ALL = 4
    | BINDER = 5    // the binder of a Π or ∀ on its own

  let private shape (nd : Node) : Shape =
    match getNodeKind nd with
    | NodeKind.LEAF -> Shape.NEUTRAL
    | NodeKind.SINGLE ->
      match flavour (mkSingle nd) with
      | Flavour.LAM -> Shape.LAM
      | Flavour.SELF -> Shape.SELF
      | _ -> Shape.BINDER
    | _ ->
      let rch = getRChild (mkBranch nd)
      if getNodeKind rch <> NodeKind.SINGLE then Shape.NEUTRAL
      else
        match flavour (mkSingle rch) with
        | Flavour.PI -> Shape.PI
        | Flavour.ALL -> Shape.ALL
        | _ -> Shape.NEUTRAL

  let inline private isApp (nd : Node) =
    getNodeKind nd = NodeKind.BRANCH && shape nd = Shape.NEUTRAL

  let inline private isLam (nd : Node) =
    getNodeKind nd = NodeKind.SINGLE && flavour (mkSingle nd) = Flavour.LAM


  (* ***** Holders ***** *)

  // Reduction replaces and frees nodes in place, so every node the checker
  // keeps is the child of a holder, and is read from the holder again after
  // anything that may reduce. A held term never has a bound variable free.

  let inline private hold (nd : Node) : Single = holdRoot nd

  let inline private held (h : Single) : Node = getChild h

  let private discard (nd : Node) =
    if getNodeKind nd <> NodeKind.LEAF && isEmpty (getParents nd) then
      freeNode nd

  let private drop (h : Single) = discard (releaseRoot h)

  let private retarget (h : Single) (nd : Node) =
    let old = held h
    unlink (getChildUplink h)
    connectChild h nd
    discard old

  let private freeVar (s : Single) =
    if not (isEmpty (getLeafParents (getLeaf s))) then
      failwith "Self: a variable is still referenced at the end of its scope."
    deallocSingle s

  // The body of the binder with its variable replaced by arg, held.
  // The binder must have another parent, so that it is copied and not consumed.
  let private instantiate (binder : Single) (arg : Node) : Single =
    let b = newBranch (mkNode binder) arg
    let h = hold b
    reduce (mkBranch b) |> ignore
    h


  (* ***** Declarations ***** *)

  type private Entry =
    { Id : string
      Leaf : Node
      mutable Sig : Single        // holds |T|
      mutable Def : Single        // holds |t|
      mutable Arity : int         // the leading λ of |t|
      mutable Computes : bool }   // what follows them is not ★, Π, ∀ or ι

  let private table = ResizeArray<Entry> ()
  let private indexOf = Dictionary<string, int> ()

  let mutable private star = mkNode -1
  let mutable private hStar = mkSingle -1

  let private entry (c : string) : Entry =
    match indexOf.TryGetValue c with
    | true, i -> table[i]
    | _ -> reject $"Unknown constant {c}."


  (* ***** Printing ***** *)

  let private leafName (l : Leaf) =
    match leafFlavour l with
    | Flavour.CONST -> table[leafIndex l].Id
    | Flavour.STAR -> "★"
    | _ -> getName (leafIndex l)

  let private showLimit = 300

  let rec private appendNode (sb : StringBuilder) (nd : Node) : unit =
    if sb.Length < showLimit then
      match getNodeKind nd with
      | NodeKind.LEAF -> sb.Append (leafName (mkLeaf nd)) |> ignore
      | NodeKind.SINGLE ->
        let s = mkSingle nd
        let binder = if flavour s = Flavour.SELF then "ι" else "λ"
        sb.Append(binder).Append(leafName (getLeaf s)).Append(".") |> ignore
        appendNode sb (getChild s)
      | _ ->
        let b = mkBranch nd
        match shape nd with
        | Shape.NEUTRAL ->
          sb.Append "(" |> ignore
          appendNode sb (getLChild b)
          sb.Append " " |> ignore
          appendNode sb (getRChild b)
          sb.Append ")" |> ignore
        | sh ->
          let s = mkSingle (getRChild b)
          let former = if sh = Shape.PI then "Π" else "∀"
          sb.Append(former).Append(leafName (getLeaf s)).Append(":") |> ignore
          appendNode sb (getLChild b)
          sb.Append "." |> ignore
          appendNode sb (getChild s)

  let private show (nd : Node) : string =
    let sb = StringBuilder ()
    appendNode sb nd
    if sb.Length >= showLimit then sb.Append " …" |> ignore
    sb.ToString ()


  (* ***** Erasure ***** *)

  // Builds |t|. Only used where the erasure is needed before t is checked.
  let rec private erase (env : Map<string, Node>) (t : Term) : Node =
    match t with
    | Var x ->
      match Map.tryFind x env with
      | Some nd -> nd
      | None -> reject $"Unbound variable {x}."
    | Const c -> (entry c).Leaf
    | Star -> star
    | Pi (x, a, b) ->
      let dom = erase env a
      newBranch dom (mkNode (eraseBinder env Flavour.PI x b))
    | All (x, a, b) ->
      let dom = erase env a
      newBranch dom (mkNode (eraseBinder env Flavour.ALL x b))
    | Iota (x, u) -> mkNode (eraseBinder env Flavour.SELF x u)
    | Lam (x, u) -> mkNode (eraseBinder env Flavour.LAM x u)
    | ELam (x, u) ->
      // x may occur in let-bound terms that are dropped again.
      let s = newBlock (word (addName x) Flavour.LAM)
      let nd = erase (Map.add x (leafOf s) env) u
      freeVar s
      nd
    | App (u, w) ->
      let func = erase env u
      newBranch func (erase env w)
    | EApp (u, _) | Ann (u, _) | New u | Use u -> erase env u
    | Let (x, u, w) ->
      let hu = hold (erase env u)
      let hw = hold (erase (Map.add x (held hu) env) w)
      drop hu
      releaseRoot hw

  and private eraseBinder env (fl : Flavour) (x : string) (body : Term) : Single =
    let s = newBlock (word (addName x) fl)
    connectChild s (erase (Map.add x (leafOf s) env) body)
    s


  (* ***** Reduction ***** *)

  let private spine = FixedStack<Branch> (pown 2 16)

  // Weak head β-reduction, in place, of what h holds. Constants stay folded.
  let private whnfBeta (h : Single) =
    let mutable nd = held h
    let mutable go = true
    while go do
      if isApp nd then
        spine.Push (mkBranch nd)
        nd <- getLChild (mkBranch nd)
      elif spine.Count > 0 && isLam nd then
        nd <- reduce (spine.Pop ())
      else
        go <- false
    spine.Clear ()

  let private headIsConst (nd : Node) =
    let mutable hd = nd
    while isApp hd do hd <- getLChild (mkBranch hd)
    getNodeKind hd = NodeKind.LEAF && leafFlavour (mkLeaf hd) = Flavour.CONST

  // Makes h hold a copy of its spine with the definition in place of the head
  // constant. The original spine is left as it is for its other parents.
  let private unfold (h : Single) =
    let mutable hd = held h
    while isApp hd do
      spine.Push (mkBranch hd)
      hd <- getLChild (mkBranch hd)
    let mutable nd = held table[leafIndex (mkLeaf hd)].Def
    while spine.Count > 0 do
      nd <- newBranch nd (getRChild (spine.Pop ()))
    retarget h nd

  // S ⇓ W: afterwards h holds ★, a type former, an abstraction or a spine
  // with a variable at its head.
  let private whnf (h : Single) =
    whnfBeta h
    while headIsConst (held h) do
      unfold h
      whnfBeta h

  // The head of a call, or nil. A call is a computing constant applied to at
  // least as many arguments as its definition has leading λ.
  let private callee (nd : Node) : Node =
    let mutable hd = nd
    let mutable n = 0
    while isApp hd do
      n <- n + 1
      hd <- getLChild (mkBranch hd)
    if getNodeKind hd = NodeKind.LEAF && leafFlavour (mkLeaf hd) = Flavour.CONST then
      let e = table[leafIndex (mkLeaf hd)]
      if e.Computes && n >= e.Arity then hd else mkNode -1
    else mkNode -1

  // Weak head reduction that also unfolds calls. Other constants stay folded.
  let private whnfCalls (h : Single) =
    whnfBeta h
    while not (isNil (callee (held h))) do
      unfold h
      whnfBeta h


  (* ***** Conversion ***** *)

  let private holdArgs (nd : Node) : Single[] =
    let mutable n = 0
    let mutable nd' = nd
    while isApp nd' do
      n <- n + 1
      nd' <- getLChild (mkBranch nd')
    let args = Array.zeroCreate<Single> n
    nd' <- nd
    while isApp nd' do
      n <- n - 1
      args[n] <- hold (getRChild (mkBranch nd'))
      nd' <- getLChild (mkBranch nd')
    args

  let private headOf (nd : Node) : Node =
    let mutable hd = nd
    while isApp hd do hd <- getLChild (mkBranch hd)
    hd

  // Compares the bodies of two binders, both held by the caller.
  let private underBinders (cmp : Single -> Single -> bool) (s : Single) (s' : Single) : bool =
    let v = newBlock (word (leafIndex (getLeaf s)) Flavour.LAM)
    let hb = instantiate s (leafOf v)
    let hb' = instantiate s' (leafOf v)
    let ok = cmp hb hb'
    drop hb; drop hb'
    freeVar v
    ok

  // Compares two Π or two ∀ types.
  let private products (cmp : Single -> Single -> bool) (p : Node) (q : Node) : bool =
    let ha = hold (getLChild (mkBranch p))
    let ha' = hold (getLChild (mkBranch q))
    let hb = hold (getRChild (mkBranch p))
    let hb' = hold (getRChild (mkBranch q))
    let ok = cmp ha ha' && underBinders cmp (mkSingle (held hb)) (mkSingle (held hb'))
    drop ha; drop ha'; drop hb; drop hb'
    ok

  // Conversion without unfolding any constant.
  let rec private conv0 (hp : Single) (hq : Single) : bool =
    if held hp = held hq then true
    else
      whnfBeta hp
      whnfBeta hq
      let p = held hp
      let q = held hq
      if p = q then true
      else
        let sh = shape p
        if sh <> shape q then false
        else
          match sh with
          | Shape.NEUTRAL ->
            let hd = headOf p
            if hd <> headOf q || getNodeKind hd <> NodeKind.LEAF then false
            else
              let args = holdArgs p
              let args' = holdArgs q
              let mutable ok = (args.Length = args'.Length)
              let mutable i = 0
              while ok && i < args.Length do
                ok <- conv0 args[i] args'[i]
                i <- i + 1
              for h in args do drop h
              for h in args' do drop h
              ok
          | Shape.LAM | Shape.SELF -> underBinders conv0 (mkSingle p) (mkSingle q)
          | Shape.PI | Shape.ALL -> products conv0 p q
          | _ -> false

  // Argument pairs found different, remembered while the fallback of their
  // spines runs. A nil pair stands for spines of different lengths.
  let private failed = ResizeArray<struct (Single * Single)> ()

  let private knownDifferent (p : Node) (q : Node) : bool =
    let mutable found = false
    let mutable i = failed.Count - 1
    while not found && i >= 0 do
      let struct (fa, fb) = failed[i]
      found <- not (isNil fa) && held fa = p && held fb = q
      i <- i - 1
    found

  let private forget () =
    let struct (fa, fb) = failed[failed.Count - 1]
    failed.RemoveAt (failed.Count - 1)
    if not (isNil fa) then
      drop fa
      drop fb

  // Pairs whose unfoldings are being compared.
  let private inProgress = ResizeArray<struct (Single * Single)> ()

  let private beingUnfolded (hp : Single) (hq : Single) : bool =
    let mutable found = false
    let mutable i = inProgress.Count - 1
    while not found && i >= 0 do
      let struct (ip, iq) = inProgress[i]
      found <- conv0 hp ip && conv0 hq iq
      i <- i - 1
    found

  // May reduce and unfold what the two holders hold.
  let rec private conv (hp : Single) (hq : Single) : bool =
    if held hp = held hq then true
    else
      whnfBeta hp
      whnfBeta hq
      let p = held hp
      let q = held hq
      if p = q then true
      elif knownDifferent p q then false
      else
        let c = callee p
        if isNil c || c <> callee q then convValues hp hq
        elif convArgs hp hq then true
        else
          // Two calls of one constant with different arguments: evaluate both.
          let ok = convValues hp hq
          forget ()
          ok

  and private convValues (hp : Single) (hq : Single) : bool =
    whnfCalls hp
    whnfCalls hq
    let p = held hp
    let q = held hq
    if p = q then true
    else
      let sh = shape p
      if sh <> shape q then convUnfolding hp hq
      else
        match sh with
        | Shape.NEUTRAL -> convSpines hp hq
        | Shape.LAM | Shape.SELF -> underBinders conv (mkSingle p) (mkSingle q)
        | Shape.PI | Shape.ALL -> products conv p q
        | _ -> false

  and private convSpines (hp : Single) (hq : Single) : bool =
    let hd = headOf (held hp)
    if hd <> headOf (held hq) || getNodeKind hd <> NodeKind.LEAF then
      convUnfolding hp hq
    elif convArgs hp hq then true
    else
      let ok = convUnfolding hp hq
      forget ()
      ok

  // Compares the arguments of two spines, pairs of abstractions last. If it
  // fails, the pair that differed is left on `failed` for the caller to forget.
  and private convArgs (hp : Single) (hq : Single) : bool =
    let args = holdArgs (held hp)
    let args' = holdArgs (held hq)
    let n = args.Length
    if n <> args'.Length then
      for h in args do drop h
      for h in args' do drop h
      failed.Add (struct (mkSingle -1, mkSingle -1))
      false
    else
      let late = Array.zeroCreate<bool> n
      for i in 0 .. n - 1 do
        whnfBeta args[i]
        whnfBeta args'[i]
        late[i] <- isLam (held args[i]) && isLam (held args'[i])
      let mutable bad = -1
      for pass in 0 .. 1 do
        let mutable i = 0
        while bad < 0 && i < n do
          if late[i] = (pass = 1) then
            // conv may unfold what it is given; the remembered pair must stay as it is.
            let a = hold (held args[i])
            let a' = hold (held args'[i])
            if not (conv a a') then bad <- i
            drop a
            drop a'
          i <- i + 1
      for i in 0 .. n - 1 do
        if i <> bad then
          drop args[i]
          drop args'[i]
      if bad >= 0 then failed.Add (struct (args[bad], args'[bad]))
      bad < 0

  // Unfolds each side that has a constant at its head, and compares again,
  // unless the same pair is already being compared that way.
  and private convUnfolding (hp : Single) (hq : Single) : bool =
    let up = headIsConst (held hp)
    let uq = headIsConst (held hq)
    if not (up || uq) || beingUnfolded hp hq then false
    else
      inProgress.Add (struct (hold (held hp), hold (held hq)))
      if up then unfold hp
      if uq then unfold hq
      let ok = conv hp hq
      let struct (ip, iq) = inProgress[inProgress.Count - 1]
      inProgress.RemoveAt (inProgress.Count - 1)
      drop ip
      drop iq
      ok


  (* ***** Typing ***** *)

  // A variable of the context: what it stands for in erased terms (its leaf,
  // or the definition of a let-bound variable) and its type, both held.
  [<Struct>]
  type private Binding = { Value : Single; TypeOf : Single }

  type private Context = Map<string, Binding>

  let private dropBinding (b : Binding) = drop b.Value; drop b.TypeOf

  let private envOf (ctx : Context) : Map<string, Node> =
    Map.map (fun _ b -> held b.Value) ctx

  // The two functions return held erasures (and types) that the caller drops.
  // The expected type of check stays with the caller.

  // Γ ⊢ t ⇒ T, returning |t| and T.
  let rec private infer (ctx : Context) (t : Term) : struct (Single * Single) =
    match t with
    | Var x ->
      match Map.tryFind x ctx with
      | Some b -> struct (hold (held b.Value), hold (held b.TypeOf))
      | None -> reject $"Unbound variable {x}."
    | Const c ->
      let e = entry c
      struct (hold e.Leaf, hold (held e.Sig))
    | Star -> struct (hold star, hold star)
    | Pi (x, a, b) -> struct (product ctx Flavour.PI x a b, hold star)
    | All (x, a, b) -> struct (product ctx Flavour.ALL x a b, hold star)
    | Iota (x, body) ->
      // The type of x is the erasure of this very term.
      let e = hold (erase (envOf ctx) t)
      let s = newBlock (word (addName x) Flavour.LAM)
      let bnd = { Value = hold (leafOf s); TypeOf = hold (held e) }
      drop (check (Map.add x bnd ctx) body hStar)
      dropBinding bnd
      freeVar s
      struct (e, hold star)
    | App (f, u) ->
      let struct (ef, hs) = infer ctx f
      whnf hs
      if shape (held hs) <> Shape.PI then
        reject $"Applied to an argument, but its type is {show (held hs)}."
      let ha = hold (getLChild (mkBranch (held hs)))
      let hb = hold (getRChild (mkBranch (held hs)))
      drop hs
      let eu = check ctx u ha
      let ty = instantiate (mkSingle (held hb)) (held eu)
      let e = hold (newBranch (held ef) (held eu))
      drop ha; drop hb; drop ef; drop eu
      struct (e, ty)
    | EApp (f, u) ->
      let struct (ef, hs) = infer ctx f
      whnf hs
      if shape (held hs) <> Shape.ALL then
        reject $"Applied to an erased argument, but its type is {show (held hs)}."
      let ha = hold (getLChild (mkBranch (held hs)))
      let hb = hold (getRChild (mkBranch (held hs)))
      drop hs
      let eu = check ctx u ha
      let ty = instantiate (mkSingle (held hb)) (held eu)
      drop ha; drop hb; drop eu
      struct (ef, ty)
    | Use u ->
      let struct (e, hs) = infer ctx u
      whnf hs
      if shape (held hs) <> Shape.SELF then
        reject $"use: the type {show (held hs)} is not a self type."
      let ty = instantiate (mkSingle (held hs)) (held e)
      drop hs
      struct (e, ty)
    | Let (x, u, w) ->
      let struct (eu, tu) = infer ctx u
      let bnd = { Value = eu; TypeOf = tu }
      let res = infer (Map.add x bnd ctx) w
      dropBinding bnd
      res
    | Ann (u, ty) ->
      let hty = check ctx ty hStar
      struct (check ctx u hty, hty)
    | Lam (x, _) -> reject $"Cannot infer the type of λ{x}; annotate it."
    | ELam (x, _) -> reject $"Cannot infer the type of Λ{x}; annotate it."
    | New _ -> reject "Cannot infer the type of new; annotate it."

  // Γ ⊢ t ⇐ U, returning |t|.
  and private check (ctx : Context) (t : Term) (hu : Single) : Single =
    match t with
    | Lam (x, body) ->
      let s = newBlock (word (addName x) Flavour.LAM)
      let eb = abstraction ctx Shape.PI x s body hu
      // The variable's block becomes the abstraction.
      connectChild s (held eb)
      let e = hold (mkNode s)
      drop eb
      e
    | ELam (x, body) ->
      let s = newBlock (word (addName x) Flavour.LAM)
      let eb = abstraction ctx Shape.ALL x s body hu
      freeVar s
      eb
    | New u ->
      let hw = hold (held hu)
      whnf hw
      if shape (held hw) <> Shape.SELF then
        reject $"new: the type {show (held hu)} is not a self type."
      let e = hold (erase (envOf ctx) u)
      let ty = instantiate (mkSingle (held hw)) (held e)
      drop hw
      drop (check ctx u ty)
      drop ty
      e
    | Let (x, u, w) ->
      let struct (eu, tu) = infer ctx u
      let bnd = { Value = eu; TypeOf = tu }
      let e = check (Map.add x bnd ctx) w hu
      dropBinding bnd
      e
    | _ ->
      let struct (e, hs) = infer ctx t
      let hp = hold (held hs)
      let hq = hold (held hu)
      if not (conv hp hq) then
        reject $"Type mismatch: inferred {show (held hs)}, expected {show (held hu)}."
      drop hp; drop hq; drop hs
      e

  // Checks the body of λx or Λx, whose variable is the leaf of s, against U.
  and private abstraction ctx (former : Shape) x (s : Single) body (hu : Single) =
    let hw = hold (held hu)
    whnf hw
    if shape (held hw) <> former then
      let binder = if former = Shape.PI then "λ" else "Λ"
      reject $"{binder}{x} cannot have the type {show (held hu)}."
    let pi = mkBranch (held hw)
    let bnd = { Value = hold (leafOf s); TypeOf = hold (getLChild pi) }
    let hb = instantiate (mkSingle (getRChild pi)) (leafOf s)
    drop hw
    let eb = check (Map.add x bnd ctx) body hb
    drop hb
    dropBinding bnd
    eb

  // Checks Πx:A.B or ∀x:A.B and returns its erasure.
  and private product ctx (fl : Flavour) x (a : Term) (b : Term) : Single =
    let ea = check ctx a hStar
    let s = newBlock (word (addName x) fl)
    let bnd = { Value = hold (leafOf s); TypeOf = hold (held ea) }
    let eb = check (Map.add x bnd ctx) b hStar
    dropBinding bnd
    // The variable's block becomes the binder.
    connectChild s (held eb)
    let e = hold (newBranch (held ea) (mkNode s))
    drop ea; drop eb
    e


  (* ***** Declarations ***** *)

  // The constants that occur in an erased term.
  let private constantsOf (root : Node) : ResizeArray<int> =
    let found = ResizeArray<int> ()
    let seen = HashSet<Node> ()
    let todo = Stack<Node> ()
    todo.Push root
    while todo.Count > 0 do
      let nd = todo.Pop ()
      if seen.Add nd then
        match getNodeKind nd with
        | NodeKind.LEAF ->
          if leafFlavour (mkLeaf nd) = Flavour.CONST then found.Add (leafIndex (mkLeaf nd))
        | NodeKind.SINGLE -> todo.Push (getChild (mkSingle nd))
        | _ ->
          todo.Push (getLChild (mkBranch nd))
          todo.Push (getRChild (mkBranch nd))
    found

  // Fails if a computing constant occurs in its own erased definition,
  // directly or through the erased definitions of other computing constants.
  let private checkNoRecursion () =
    let state = Array.zeroCreate<int> table.Count   // 1: on the path, 2: done
    let rec visit (i : int) =
      state[i] <- 1
      for j in constantsOf (held table[i].Def) do
        if table[j].Computes then
          if state[j] = 1 then
            let via = if i = j then "" else $", through {table[i].Id}"
            reject $"{table[j].Id}: a term constant may not occur in its own erased definition{via}."
          elif state[j] = 0 then visit j
      state[i] <- 2
    for i in 0 .. table.Count - 1 do
      if table[i].Computes && state[i] = 0 then visit i

  // Checks the declarations as a whole; constants may refer to each other.
  // Uses the global heap. After Ok it has released every block it used;
  // after Error the heap holds garbage and must be cleared.
  let checkDecls (decls : Decl list) : Result<unit, string> =
    let mutable current = ""
    try
      table.Clear ()
      indexOf.Clear ()
      failed.Clear ()
      inProgress.Clear ()
      let starBlock = newBlock (word 0 Flavour.STAR)
      star <- leafOf starBlock
      hStar <- hold star
      let blocks = ResizeArray<Single> ()
      for d in decls do
        current <- d.Name
        if indexOf.ContainsKey d.Name then reject "Declared twice."
        let blk = newBlock (word table.Count Flavour.CONST)
        blocks.Add blk
        indexOf.Add (d.Name, table.Count)
        table.Add
          { Id = d.Name; Leaf = leafOf blk; Sig = mkSingle -1; Def = mkSingle -1
            Arity = 0; Computes = false }

      // 1. The side condition, and the erasure of every type and body.
      for d in decls do
        current <- d.Name
        erasedVars d.Type |> ignore
        erasedVars d.Body |> ignore
        let e = entry d.Name
        e.Sig <- hold (erase Map.empty d.Type)
        e.Def <- hold (erase Map.empty d.Body)
        let mutable body = held e.Def
        while isLam body do
          e.Arity <- e.Arity + 1
          body <- getChild (mkSingle body)
        e.Computes <- shape body = Shape.NEUTRAL && body <> star
      current <- ""
      checkNoRecursion ()

      // 2. Every type is a type.
      for d in decls do
        current <- d.Name
        drop (check Map.empty d.Type hStar)

      // 3. Every body has its type.
      for d in decls do
        current <- d.Name
        drop (check Map.empty d.Body (entry d.Name).Sig)

      for e in table do
        drop e.Sig
        drop e.Def
      for blk in blocks do freeVar blk
      drop hStar
      freeVar starBlock
      Ok ()
    with TypeError msg ->
      Error (if current = "" then msg else $"{current}: {msg}")
