namespace BUP

module internal Memory =

  open System.Collections.Generic
  
  // Every block is 8 words and starts at a multiple of 8:
  //
  //   offset   branch         single
  //     0      parents        leaf name id
  //     1      cache          single parents
  //     2      left child     leaf parents
  //     3      left next      child
  //     4      left back      next
  //     5      right child    back
  //     6      right next
  //     7      right back
  //
  // A node is addressed by its parents slot and an uplink by its child slot,
  // so the low bits of a pointer are its NodeKind or UplinkRel.

  let private capacity = pown 2 30

  let internal heap = Array.zeroCreate<int> capacity
  let mutable address = 0

  // Freed blocks of either kind, chained through their last word.
  let mutable private freeBlocks = -1

  let internal clearHeap () =
    Array.fill heap 0 address 0
    address <- 0
    freeBlocks <- -1

  let inline private allocBlock () =
    let blk = freeBlocks
    if blk <> -1 then
      freeBlocks <- heap[blk + 7]
      blk
    else
      let addr = address
      address <- addr + 8
      addr

  let internal allocSingle () =
    let blk = allocBlock ()
    heap[blk + 1] <- -1
    heap[blk + 2] <- -1
    mkSingle (blk + 1)
  
  let internal deallocSingle (s : Single) =
    let blk = int s - 1
    heap[blk + 7] <- freeBlocks
    freeBlocks <- blk

  let internal allocBranch () =
    let blk = allocBlock ()
    heap[blk] <- -1
    heap[blk + 1] <- -1
    mkBranch blk
  
  let deallocBranch (b : Branch) =
    heap[int b + 7] <- freeBlocks
    freeBlocks <- int b

  // Blocks in use: allocated and not on the free list.
  let internal liveBlocks () =
    let mutable n = address / 8
    let mutable blk = freeBlocks
    while blk <> -1 do
      n <- n - 1
      blk <- heap[blk + 7]
    n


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