namespace BUP

[<AutoOpen>]
module internal Library =

  open Memory

  (* ***** ***** *)

  let inline getRelation (lk : Uplink) =
    toEnum<UplinkRel> heap[int lk]
    
  let inline getNext (lk : Uplink) = mkUplink (heap[int lk + 1])
  let inline setNext (lk : Uplink) (nxt : Uplink) =
    heap[int lk + 1] <- int nxt

  let inline getNextSlot (lk : Uplink) = mkUplinkDLL (int lk + 1)
  
  // The slot that points at this uplink: a head slot, or the next slot of the preceding uplink.
  let inline getBack (lk : Uplink) = mkUplinkDLL (heap[int lk + 2])
  let inline setBack (lk : Uplink) (slot : UplinkDLL) =
    heap[int lk + 2] <- int slot

  let inline getNode (lk : Uplink) = mkNode (int lk - heap[int lk])

  // The child slot of an uplink is the word right before it.
  let inline setUplinkChild (lk : Uplink) (ch : Node) =
    heap[int lk - 1] <- int ch
    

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
  
  let inline getLeafId (l : Leaf) = heap[int l] &&& 3

  let inline getLeafNameId (l : Leaf) = heap[int l] >>> 2
  let inline setLeafNameId l nameId =
    heap[int l] <- ((nameId <<< 2) ||| int NodeKind.LEAF)

  let inline getLeafName (l : Leaf) = getName (getLeafNameId l)
  let inline setLeafName (l : Leaf) (name : string) =
    setLeafNameId l (addName name)

  let inline getLeafParents (l : Leaf) = mkUplinkDLL (int l + 1)
  

  (* ***** ***** *)
  
  let inline getSingleId (s : Single) = heap[int s]
    
  let inline getLeaf (s : Single) = mkLeaf (int s + 2) 
    
  let inline getChild (s : Single) = mkNode (heap[int s + 4])
  let inline setChild (s : Single) (ch : Node) = heap[int s + 4] <- int ch
    
  let inline getChildUplink (s : Single) = mkUplink (int s + 5)
  
  let inline getSingleParents (s : Single) = mkUplinkDLL (int s + 1)
    
  let inline initializeSingle (s : Single) (nameId : int) =
    setLeafNameId (getLeaf s) nameId
    

  (* ***** ***** *)

  let inline getBranchId (b : Branch) = heap[int b]
    
  let inline getLChild (b : Branch) = mkNode heap[int b + 3]
  let inline setLChild (b : Branch) (lch : Node) = heap[int b + 3] <- int lch
  
  let inline getRChild (b : Branch) = mkNode heap[int b + 7]
  let inline setRChild (b : Branch) (rch : Node) = heap[int b + 7] <- int rch
  
  let inline getLChildUplink (b : Branch) = mkUplink (int b + 4)
  
  let inline getRChildUplink (b : Branch) = mkUplink (int b + 8)
  
  let inline getBranchParents (b : Branch) = mkUplinkDLL (int b + 1)
  
  let inline getCache (b : Branch) = mkBranch (heap[int b + 2])
  let inline setCache (b : Branch) (cc : Branch) = heap[int b + 2] <- int cc

  let inline clearCache (b : Branch) = setCache b (mkBranch -1)
  

  (* ***** ***** *)

  let inline getNodeKind (nd : Node) = toEnum<NodeKind> (heap[int nd] &&& 3)

  // The parents slot is the second word of a leaf, a single and a branch alike.
  let inline getParents (nd : Node) : UplinkDLL = mkUplinkDLL (int nd + 1)

  let inline initializeParents (nd : Node) = initializeDLL (getParents nd)

  let inline addToParents (lk : Uplink) (nd : Node) =
    append (getParents nd) lk