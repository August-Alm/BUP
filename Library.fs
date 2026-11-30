namespace BUP

[<AutoOpen>]
module internal Library =

  open Memory

  (* ***** ***** *)

  let inline getRelation (lk : Uplink) =
    toEnum<UplinkRel> (int lk &&& 7)
    
  let inline getNext (lk : Uplink) = mkUplink (heap[int lk + 1])
  let inline setNext (lk : Uplink) (nxt : Uplink) =
    heap[int lk + 1] <- int nxt

  let inline getNextSlot (lk : Uplink) = mkUplinkDLL (int lk + 1)
  
  // The slot that points at this uplink: a head slot, or the next slot of the preceding uplink.
  let inline getBack (lk : Uplink) = mkUplinkDLL (heap[int lk + 2])
  let inline setBack (lk : Uplink) (slot : UplinkDLL) =
    heap[int lk + 2] <- int slot

  let inline getNode (lk : Uplink) =
    match getRelation lk with
    | UplinkRel.RCHILD -> mkNode (int lk - 5)
    | _ -> mkNode (int lk - 2)

  // An uplink is addressed by its child slot.
  let inline setUplinkChild (lk : Uplink) (ch : Node) =
    heap[int lk] <- int ch
    

  (* ***** ***** *)

  let inline getHead (lks : UplinkDLL) = mkUplink heap[int lks]
  let inline setHead (lks : UplinkDLL) (h : Uplink) = heap[int lks] <- int h
  
  let inline initializeDLL (lks : UplinkDLL) = setHead lks (mkUplink -1)

  let inline isEmpty (lks : UplinkDLL) = isNil (getHead lks)
  
  let inline isLengthOne (lks : UplinkDLL) : bool =
    let h = getHead lks
    if isNil h then false
    elif isNil (getNext h) then true
    else false 

  let inline append (lks : UplinkDLL) (lk : Uplink) =
    let h = getHead lks
    setNext lk h
    setBack lk lks
    if not (isNil h) then setBack h (getNextSlot lk)
    setHead lks lk

  // The next and back fields of an unlinked uplink are left stale; append overwrites both.
  let inline unlink (lk : Uplink) =
    let nxt = getNext lk
    let back = getBack lk
    setHead back nxt
    if not (isNil nxt) then setBack nxt back
  
  let inline iterDLL ([<InlineIfLambda>] a : Uplink -> unit) (lks : UplinkDLL) =
    let mutable lk = getHead lks
    if isNil lk then ()
    else
      let mutable nxt = mkUplink -1
      while not (isNil lk) do
        a lk; nxt <- getNext lk; lk <- nxt

  (* ***** ***** *)
  
  let inline getLeafId (l : Leaf) = int l

  let inline getLeafNameId (l : Leaf) = heap[int l - 2]
  let inline setLeafNameId l nameId =
    heap[int l - 2] <- nameId

  let inline getLeafName (l : Leaf) = getName (getLeafNameId l)
  let inline setLeafName (l : Leaf) (name : string) =
    setLeafNameId l (addName name)

  let inline getLeafParents (l : Leaf) = mkUplinkDLL (int l)
  

  (* ***** ***** *)
  
  let inline getLeaf (s : Single) = mkLeaf (int s + 1) 
    
  let inline getChild (s : Single) = mkNode (heap[int s + 2])
  let inline setChild (s : Single) (ch : Node) = heap[int s + 2] <- int ch
    
  let inline getChildUplink (s : Single) = mkUplink (int s + 2)
  let inline getChildUplinkOwner (lk : Uplink) = mkSingle (int lk - 2)
  
  let inline getSingleParents (s : Single) = mkUplinkDLL (int s)
    
  let inline initializeSingle (s : Single) (nameId : int) =
    setLeafNameId (getLeaf s) nameId
    

  (* ***** ***** *)

  let inline getLChild (b : Branch) = mkNode heap[int b + 2]
  let inline setLChild (b : Branch) (lch : Node) = heap[int b + 2] <- int lch
  
  let inline getRChild (b : Branch) = mkNode heap[int b + 5]
  let inline setRChild (b : Branch) (rch : Node) = heap[int b + 5] <- int rch
  
  let inline getLChildUplink (b : Branch) = mkUplink (int b + 2)
  let inline getLChildUplinkOwner (lk : Uplink) = mkBranch (int lk - 2)
  
  let inline getRChildUplink (b : Branch) = mkUplink (int b + 5)
  let inline getRChildUplinkOwner (lk : Uplink) = mkBranch (int lk - 5)
  
  let inline getBranchParents (b : Branch) = mkUplinkDLL (int b)
  
  let inline getCache (b : Branch) = mkBranch (heap[int b + 1])
  let inline setCache (b : Branch) (cc : Branch) = heap[int b + 1] <- int cc

  let inline clearCache (b : Branch) = setCache b (mkBranch -1)
  

  (* ***** ***** *)

  let inline getNodeKind (nd : Node) = toEnum<NodeKind> (int nd &&& 7)

  // A node is addressed by its parents slot.
  let inline getParents (nd : Node) : UplinkDLL = mkUplinkDLL (int nd)

  let inline initializeParents (nd : Node) = initializeDLL (getParents nd)

  let inline addToParents (lk : Uplink) (nd : Node) =
    append (getParents nd) lk