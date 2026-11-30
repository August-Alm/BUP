namespace BUP

module Upcopy =

  open Memory
  open Library
  open System.Collections.Generic

  // Copied branches, chained through the cache slots of their copies.
  let mutable private trail = mkBranch -1

  let inline private setCopy (b : Branch) (cc : Branch) =
    setCache b cc
    setCache cc trail
    trail <- b

  let private clearCaches () =
    let mutable b = trail
    while not (isNil b) do
      let cc = getCache b
      let nxt = getCache cc
      clearCache b
      clearCache cc
      addToParents (getLChildUplink cc) (getLChild cc)
      addToParents (getRChildUplink cc) (getRChild cc)
      b <- nxt
    trail <- mkBranch -1
  
  let private delPar (nd : Node) (lk : Uplink) =
    let lks = getParents nd
    if isLengthOne lks then
      initializeParents nd
    else
      let h = getHead lks
      if h = lk then setHead lks (getNext h)
      unlink lk

  let freeStack = FixedStack<Node> (pown 2 15)
  
  let private freeNode (nd : Node) =
    freeStack.Push nd
    while freeStack.Count > 0 do
      let nd = freeStack.Pop ()
      match getNodeKind nd with
      | NodeKind.LEAF -> ()
      | NodeKind.SINGLE ->
        let s = mkSingle nd
        let ch = getChild s
        delPar ch (getChildUplink s)
        if isEmpty (getParents ch) then freeStack.Push ch
        deallocSingle s
      | NodeKind.BRANCH ->
        let b = mkBranch nd
        let lch = getLChild b
        let rch = getRChild b
        // Check after each removal: lch and rch may be the same node.
        delPar lch (getLChildUplink b)
        if isEmpty (getParents lch) then freeStack.Push lch
        delPar rch (getRChildUplink b)
        if isEmpty (getParents rch) then freeStack.Push rch
        deallocBranch b

  let private installChild (nd : Node) (lk : Uplink) =
    match getRelation lk with
    | UplinkRel.CHILD -> setChild (mkSingle (getNode lk)) nd
    | UplinkRel.LCHILD -> setLChild (mkBranch (getNode lk)) nd
    | UplinkRel.RCHILD -> setRChild (mkBranch (getNode lk)) nd
  
  let private replaceChild (newch : Node) (oldpars : UplinkDLL) =
    if not (isEmpty oldpars) then
      let mutable lk = getHead oldpars 
      let mutable nxt = getNext lk
      installChild newch lk
      while not (isNil nxt) do
        lk <- nxt
        nxt <- getNext lk
        installChild newch lk
      let newpars = getParents newch
      if not (isEmpty newpars) then link lk (getHead newpars)
      setHead newpars (getHead oldpars)
      initializeDLL oldpars
  
  let private upcopyArgs = FixedStack<struct (Node * UplinkDLL)> (pown 2 15)

  let inline private pushArg x = fun lks -> upcopyArgs.Push (struct (x, lks))

  let inline private newSingle oldvar body =
    let varpars = getLeafParents oldvar
    let s = allocSingle ()
    initializeSingle s (getLeafNameId oldvar)
    setChild s body
    addToParents (getChildUplink s) body
    let var = mkNode (getLeaf s)
    pushArg var varpars
    mkNode s

  let inline private newBranch func argm =
    let b = allocBranch ()
    setLChild b func
    setRChild b argm
    mkNode b
  
  let private upcopy () =
    while upcopyArgs.Count > 0 do
      let struct (child, parUplks) = upcopyArgs.Pop ()
      let mutable newChild = child
      let mutable parUplk = getHead parUplks
      while not (isNil parUplk) do
        let nxt = getNext parUplk
        let mutable nd = mkNode -1
        let mutable pars = mkUplinkDLL -1
        match getRelation parUplk with
        | UplinkRel.CHILD ->
          let s = mkSingle (getNode parUplk)
          nd <- newSingle (getLeaf s) newChild
          pars <- getSingleParents s
        | UplinkRel.LCHILD ->
          let b = mkBranch (getNode parUplk)
          let cc = getCache b
          if isNil cc then
            nd <- newBranch newChild (getRChild b)
            setCopy b (mkBranch nd)
            pars <- getBranchParents b
          else
            setLChild cc newChild
        | UplinkRel.RCHILD ->
          let b = mkBranch (getNode parUplk)
          let cc = getCache b
          if isNil cc then
            nd <- newBranch (getLChild b) newChild
            setCopy b (mkBranch nd)
            pars <- getBranchParents b
          else
            setRChild cc newChild
        if isNil nd then
          parUplk <- nxt
        elif isNil nxt then
          // Last parent: continue upwards without going through the stack.
          newChild <- nd
          parUplk <- getHead pars
        else
          pushArg nd pars
          parUplk <- nxt

  let private singleStack = FixedStack<Single> (pown 2 15)

  let private reduce (redex : Branch) =
    let func = mkSingle (getLChild redex)
    let argm = getRChild redex
    let var = getLeaf func
    let body = getChild func
    let lampars = getSingleParents func
    let varpars = getLeafParents var

    if isEmpty varpars then
      replaceChild body (getBranchParents redex)
      freeNode (mkNode redex)
      body

    elif isLengthOne lampars then
      replaceChild argm varpars
      let answer = getChild func
      replaceChild answer (getBranchParents redex)
      delPar argm (getRChildUplink redex)
      delPar (mkNode func) (getLChildUplink redex)
      deallocBranch redex
      delPar (getChild func) (getChildUplink func)
      deallocSingle func
      answer

    else

      let inline scandown (nd : Node) =
        let inline helper (nd : Node) (knd : NodeKind) =
          if knd = NodeKind.LEAF then
            argm
          else // NodeKind.BRANCH
            let b = mkBranch nd
            let b' = newBranch (getLChild b) (getRChild b) 
            setCopy b (mkBranch b')
            pushArg argm varpars
            b'
        let mutable deepChild =
          match getNodeKind nd with
          | NodeKind.SINGLE ->
            let mutable s = mkSingle nd
            let mutable ch = getChild s
            let mutable k = getNodeKind ch
            singleStack.Push s
            while k = NodeKind.SINGLE do
              s <- mkSingle ch
              ch <- getChild s
              k <- getNodeKind ch
              singleStack.Push s
            helper ch k
          | knd -> helper nd knd
        let mutable g = mkSingle -1
        while singleStack.TryPop &g do
          deepChild <- newSingle (getLeaf g) deepChild
        deepChild
        
      let answer = scandown body

      upcopy () // Where the action is.

      clearCaches ()

      replaceChild answer (getBranchParents redex)
      freeNode (mkNode redex)
      answer
  
  let inline private isRedex (nd : Node) : Branch =
    if getNodeKind nd <> NodeKind.BRANCH then
      mkBranch -1
    else
      let b = mkBranch nd
      if getNodeKind (getLChild b) = NodeKind.SINGLE then b
      else mkBranch -1

  // A parent for the root: without one, reducing a root redex can free its own result.
  let private holdRoot (nd : Node) =
    let h = allocSingle ()
    setChild h nd
    addToParents (getChildUplink h) nd
    h

  let private releaseRoot (h : Single) =
    let nd = getChild h
    delPar nd (getChildUplink h)
    deallocSingle h
    nd

  let normaliseWeakHead (nd : Node byref) =
    let h = holdRoot nd
    let mutable b = isRedex nd
    while not (isNil b) do
      b <- isRedex (reduce b)
    nd <- releaseRoot h

  // Branches whose left child is being normalised.
  let private pending = FixedStack<Branch> (pown 2 26)

  let normaliseIter (node : Node byref) =
    let h = holdRoot node
    let mutable nd = node
    let mutable go = true
    while go do
      match getNodeKind nd with
      | NodeKind.LEAF ->
        if pending.Count = 0 then
          go <- false
        else
          let b = pending.Pop ()
          if getNodeKind (getLChild b) = NodeKind.SINGLE then nd <- reduce b
          else nd <- getRChild b
      | NodeKind.SINGLE ->
        nd <- getChild (mkSingle nd)
      | NodeKind.BRANCH ->
        pending.Push (mkBranch nd)
        nd <- getLChild (mkBranch nd)
    node <- releaseRoot h

  let rec private normRec (nd : Node byref) =
    match getNodeKind nd with
    | NodeKind.LEAF -> ()
    | NodeKind.SINGLE ->
      let mutable ch = getChild (mkSingle nd)
      normRec &ch 
    | NodeKind.BRANCH ->
      let b = mkBranch nd
      let mutable lch = getLChild b
      normRec &lch
      match getNodeKind lch with
      | NodeKind.SINGLE ->
        nd <- reduce b
        normRec &nd
      | _ ->
        let mutable rch = getRChild b
        normRec &rch

  // Can cause stack overflow.
  let normaliseRec (nd : Node byref) =
    let h = holdRoot nd
    normRec &nd
    nd <- releaseRoot h
  
  let inline normalise (nd : Node byref) = normaliseIter &nd