namespace BUP

module internal Memory =

  open System.Collections.Generic
  
  let private singleBlock =
    [|
      int NodeKind.SINGLE;
      -1; // single parents
        
      int NodeKind.LEAF; // leaf
      -1; // leaf parents
        
      -1; // child node
      int UplinkRel.CHILD;
      -1; // uplink next
      -1; // uplink back
    |]
  
  let private branchBlock = 
    [|
      int NodeKind.BRANCH;
      -1; // parents
      -1; // cache 

      -1; // left child
      int UplinkRel.LCHILD;
      -1; // next
      -1; // back

      -1; // right child
      int UplinkRel.RCHILD;
      -1;
      -1;
    |]

  let private capacity = pown 2 30

  let internal heap = Array.zeroCreate<int> capacity
  let mutable address = 0

  // Freed blocks, chained through their (left) child slot.
  let mutable private freeSingles = mkSingle -1
  let mutable private freeBranches = mkBranch -1

  let internal clearHeap () =
    Array.fill heap 0 address 0
    address <- 0
    freeSingles <- mkSingle -1
    freeBranches <- mkBranch -1

  let internal allocSingle () =
    let s = freeSingles
    if not (isNil s) then
      freeSingles <- mkSingle heap[int s + 4]
      s
    else
      let addr = address
      singleBlock.CopyTo (heap, addr)
      address <- address + singleBlock.Length
      mkSingle addr
  
  let internal deallocSingle (s : Single) =
    heap[int s + 4] <- int freeSingles
    freeSingles <- s

  let internal allocBranch () =
    let b = freeBranches
    if not (isNil b) then
      freeBranches <- mkBranch heap[int b + 3]
      b
    else
      let addr = address
      branchBlock.CopyTo (heap, addr)
      address <- address + branchBlock.Length
      mkBranch addr
  
  let deallocBranch (b : Branch) =
    heap[int b + 3] <- int freeBranches
    freeBranches <- b


  (* ***** ***** *)

  let private namesCap = pown 2 12

  let internal names = ResizeArray<string> namesCap
  let internal nameIds = Dictionary<string, int> namesCap

  let inline getNameId x = nameIds[x]

  let inline getName id = names[id]

  let addName x =
    match nameIds.TryGetValue x with
    | false, _ ->
      let id = names.Count
      names.Add x
      nameIds.Add (x, id)
      id
    | true, id ->
      nameIds[x] <- id
      id
  
  let clearNames () =
    names.Clear ()
    names.Capacity <- namesCap
    nameIds.Clear ()