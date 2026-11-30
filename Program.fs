namespace BUP

module Program =

  open Upcopy
  open Print
  open Parse
  open Parse.Input
  open FsCheck
  open FsCheck.Xunit
  open BenchmarkDotNet.Attributes
  open BenchmarkDotNet.Running

  let private churchToInt (nd : Node) : int =
    let rec loop sId zId acc (nd : Node) =
      match getNodeKind nd with
      | NodeKind.LEAF ->
        if getLeafId (mkLeaf nd) = zId then acc
        else failwith "Not a Church nat."
      | NodeKind.BRANCH ->
        let lch = getLChild (mkBranch nd)
        if
          (getNodeKind lch = NodeKind.LEAF) &&
          (getLeafId (mkLeaf lch) = sId)
        then
          loop sId zId (acc + 1) (getRChild (mkBranch nd))
        else failwith "Not a Church nat."
      | _ -> failwith "Not a Church nat."

    if getNodeKind nd = NodeKind.SINGLE then
      let sId = getLeafId (getLeaf (mkSingle nd))
      let ch = getChild (mkSingle nd)
      if getNodeKind ch = NodeKind.SINGLE then
        let zId = getLeafId (getLeaf (mkSingle ch))
        loop sId zId 0 (getChild (mkSingle ch))
      else failwith "Not a Church nat."
    else failwith "Not a Church nat."


  module private SelfExamples =

    open Self

    let private c = Const
    let private v = Var
    let private app f xs = List.fold (fun a x -> App (a, x)) f xs
    let private decl n ty body = { Name = n; Type = ty; Body = body }

    let private nat = c "Nat"
    let private one = App (c "succ", c "zero")
    let private two = App (c "succ", one)
    let private three = App (c "succ", two)
    let private eq a x y = app (c "Eq") [a; x; y]
    let private refl a x = EApp (EApp (c "refl", a), x)
    let private add x y = app (c "add") [x; y]
    let private mul x y = app (c "mul") [x; y]
    let rec private num n = if n = 0 then c "zero" else App (c "succ", num (n - 1))

    // The example of Self.md.
    let naturals =
      [ decl "Nat" Star
          (Iota ("n",
            All ("P", Pi ("m", nat, Star),
              Pi ("s", Pi ("k", nat, App (v "P", App (c "succ", v "k"))),
                Pi ("z", App (v "P", c "zero"),
                  App (v "P", v "n"))))))
        decl "zero" nat (New (ELam ("P", Lam ("s", Lam ("z", v "z")))))
        decl "succ" (Pi ("n", nat, nat))
          (Lam ("n", New (ELam ("P", Lam ("s", Lam ("z", App (v "s", v "n")))))))
        decl "pred" (Pi ("n", nat, nat))
          (Lam ("n", app (EApp (Use (v "n"), Lam ("m", nat))) [Lam ("k", v "k"); c "zero"])) ]

    let booleans =
      [ decl "Bool" Star
          (Iota ("b",
            All ("P", Pi ("x", c "Bool", Star),
              Pi ("t", App (v "P", c "true"),
                Pi ("f", App (v "P", c "false"),
                  App (v "P", v "b"))))))
        decl "true" (c "Bool") (New (ELam ("P", Lam ("t", Lam ("f", v "t")))))
        decl "false" (c "Bool") (New (ELam ("P", Lam ("t", Lam ("f", v "f"))))) ]

    let arithmetic =
      [ decl "add" (Pi ("m", nat, Pi ("n", nat, nat)))
          (Lam ("m", Lam ("n",
            app (EApp (Use (v "m"), Lam ("x", nat)))
              [ Lam ("k", App (c "succ", app (c "add") [v "k"; v "n"])); v "n" ])))
        decl "mul" (Pi ("m", nat, Pi ("n", nat, nat)))
          (Lam ("m", Lam ("n",
            app (EApp (Use (v "m"), Lam ("x", nat)))
              [ Lam ("k", app (c "add") [v "n"; app (c "mul") [v "k"; v "n"]]); c "zero" ])))
        decl "Eq" (Pi ("A", Star, Pi ("a", v "A", Pi ("b", v "A", Star))))
          (Lam ("A", Lam ("a", Lam ("b",
            All ("P", Pi ("x", v "A", Star), Pi ("p", App (v "P", v "a"), App (v "P", v "b")))))))
        decl "refl" (All ("A", Star, All ("a", v "A", eq (v "A") (v "a") (v "a"))))
          (ELam ("A", ELam ("a", ELam ("P", Lam ("p", v "p")))))
        decl "twoTimesThree" (eq nat (app (c "mul") [two; three]) (app (c "add") [three; three]))
          (Let ("six", app (c "add") [three; three], refl nat (v "six")))
        decl "sixTimesSix"
          (Let ("six", mul two three, eq nat (mul (v "six") (v "six")) (mul (add (v "six") (v "six")) three)))
          (refl nat (mul three (mul three (add two two)))) ]

    let valid = naturals @ booleans @ arithmetic

    // Each of these must be rejected when added to the valid declarations.
    let invalid =
      [ decl "bad" nat Star
        decl "bad" nat (New (ELam ("P", Lam ("s", Lam ("z", v "s")))))
        decl "bad" (Pi ("n", nat, nat)) (ELam ("n", c "zero"))
        decl "bad" (All ("A", Star, Pi ("x", v "A", Star))) (ELam ("A", Lam ("x", v "A")))
        decl "bad" (eq nat (app (c "add") [one; one]) three) (refl nat two)
        // Types that differ only through Λx.x applied to different erased arguments.
        decl "bad"
          (Let ("K", Ann (ELam ("x", v "x"), All ("x", Star, Star)),
            Pi ("a", EApp (v "K", nat), EApp (v "K", Pi ("n", nat, nat)))))
          (Lam ("a", v "a"))
        // No η.
        decl "bad"
          (Pi ("f", Pi ("x", nat, nat),
            All ("P", Pi ("g", Pi ("x", nat, nat), Star),
              Pi ("p", App (v "P", v "f"), App (v "P", Lam ("x", App (v "f", v "x")))))))
          (Lam ("f", ELam ("P", Lam ("p", v "p"))))
        // Unequal computations, closed and open.
        decl "bad" (eq nat (add three three) (add three (num 4))) (refl nat (add three three))
        decl "bad" (eq nat (mul (num 6) (num 6)) (mul (num 5) (num 7))) (refl nat (mul (num 6) (num 6)))
        decl "bad" (Pi ("k", nat, eq nat (add (v "k") three) (add (v "k") (num 4))))
          (Lam ("k", refl nat (add (v "k") three)))
        // Two different recursive types.
        decl "bad" nat (c "true") ]


  type Tests =
  
    static member private ClearEq (b : bool) : bool =
      Memory.clearHeap (); b

    [<Property>]
    static member ``1. Parsing of λf.λx.(f x)`` () =
      let str = "λf.λx.(f x)"
      let node = Parser(InputOfString str).ReadNode ()
      Tests.ClearEq ("λf.λx.(f x)" = stringOfNode node)

    [<Property>]
    static member ``2. Parsing of @f = λx.x; (f f)`` () =
      let str = "@f = λx.x; (f f))"
      let node = Parser(InputOfString str).ReadNode ()
      Tests.ClearEq ("(λx.x λx.x)" = stringOfNode node)

    [<Property>]
    static member ``3. Weak normalisation of (λx.x λy.y)`` () =
      let str = "(λx.x λy.y)"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normaliseWeakHead &node
      Tests.ClearEq ("λy.y" = stringOfNode node)

    [<Property>]
    static member ``4. Weak normalisation of @f = λx.x; (f f)`` () =
      let str = "@f = λx.x; (f f))"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normaliseWeakHead &node
      Tests.ClearEq ("λx.x" = stringOfNode node)

    [<Property>]
    static member ``5. Normalisation of @two = λs.λz.(s (s z)); (two two).`` () =
      let str = "@two = λs.λz.(s (s z)); (two two)"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq (churchToInt node = 4)

    [<Property>]
    static member ``6. Normalisation of λu.λt.(λx.@f = λy.(x (u y));((x f) f) t)`` () =
      let str = "λu.λt.(λx.@f = λy.(x (u y));((x f) f) t)"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq ("λu.λt.((t λy.(t (u y))) λy.(t (u y)))" = stringOfNode node)

    [<Property>]
    static member ``7. Normalisation of Church ((2*5)^2)^2 * (2*5)^2 = 1M.`` () =
      let str =
        "@ n2 = λs.λz.(s (s z));
         @ n5 = λs.λz.(s (s (s (s (s z)))));
         @ mul = λm.λn.λs.(m (n s));
         @ n10 = ((mul n2) n5);
         @ n100 = ((mul n10) n10);
         @ n10k = ((mul n100) n100);
         @ n1M = ((mul n10k) n100); 
         n1M"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq (churchToInt node = 1000000)

    [<Property>]
    static member ``8. Normalisation of chain of 100 pearls.`` () =
      let sb = System.Text.StringBuilder 2000
      sb.Append "@ p0 = λx.x;\n" |> ignore
      for i = 0 to 99 do sb.Append $"@ p{i + 1} = (p{i} p{i});\n" |> ignore
      sb.Append "p100" |> ignore
      let str = sb.ToString ()
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq ("λx.x" = stringOfNode node)

    [<Property>]
    static member ``9. Normalisation of factorial of eight.`` () =
      let str =
       "@ one = λs.λz.(s z);
        @ one_one = λg.((g one) one);
        @ snd = λa.λb.b;
        @ F = λp.(p λa.λb.λg.((g λs.λz.(s ((a s) z))) λs.(a (b s))));
        @ fact = λk.(((k F) one_one) snd);
        @ eight = λs.λz.(s (s (s (s (s (s (s (s z))))))));
        (fact eight)"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq (churchToInt node = 40320)

    [<Property>]
    static member ``10. Normalisation of (I (I λx.x)) with shared I.`` () =
      let str = "@I = λa.a; (I (I λx.x))"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      Tests.ClearEq ("λx.x" = stringOfNode node)

    [<Property>]
    static member ``11. Normalisation after discarding (n3 n3).`` () =
      let str =
       "@ n1 = λs.λz.(s z);
        @ n2 = λs.λz.(s (s z));
        @ n3 = λs.λz.(s (s (s z)));
        @ add = λm.λn.λs.λz.((m s) ((n s) z));
        @ mul = λm.λn.λs.(m (n s));
        @ K = λa.λb.a;
        λq.((q ((K n1) (n3 n3)))
            ((add (λv.((add v) ((mul v) n2)) n2)) (λv.((add v) ((mul v) n2)) n2)))"
      let mutable node = Parser(InputOfString str).ReadNode ()
      normalise &node
      let twelve = String.replicate 12 "(s " + "z" + String.replicate 12 ")"
      Tests.ClearEq ($"λq.((q λs.λz.(s z)) λs.λz.{twelve})" = stringOfNode node)

    [<Property>]
    static member ``12. Self: Nat, zero, succ and pred are accepted, and no block is leaked.`` () =
      let before = Memory.liveBlocks ()
      let accepted = (Self.checkDecls SelfExamples.naturals = Ok ())
      let after = Memory.liveBlocks ()
      Tests.ClearEq (accepted && after = before)

    [<Property>]
    static member ``13. Self: 2 * 3 = 3 + 3 and 6 * 6 = 12 * 3 by computation.`` () =
      let accepted = (Self.checkDecls SelfExamples.valid = Ok ())
      Tests.ClearEq accepted

    [<Property>]
    static member ``14. Self: invalid declarations are rejected.`` () =
      let rejected d =
        Memory.clearHeap ()
        match Self.checkDecls (SelfExamples.valid @ [d]) with
        | Ok () -> false
        | Error _ -> true
      Tests.ClearEq (List.forall rejected SelfExamples.invalid)
    

  // The short benchmarks only reach fully optimised code after some 60 invocations.
  [<WarmupCount(100)>]
  type Benchmarks () =

    let str50k =
      "@ n2 = λs.λz.(s (s z));
       @ n5 = λs.λz.(s (s (s (s (s z)))));
       @ mul = λm.λn.λs.(m (n s));
       @ n10 = ((mul n2) n5);
       @ n100 = ((mul n10) n10);
       @ n10k = ((mul n100) n100);
       @ n50k = ((mul n10k) n5); 
       n50k"
    
    let mutable nod50k = mkNode -1

    let strTree15 =
     let rec loop seed n =
      if n = 0 then seed
      else let s = loop seed (n - 1) in $"({s} {s})" 
     loop "λx.x" 15

    let strFact8 =
     "@ one = λs.λz.(s z);
      @ one_one = λg.((g one) one);
      @ snd = λa.λb.b;
      @ F = λp.(p λa.λb.λg.((g λs.λz.(s ((a s) z))) λs.(a (b s))));
      @ fact = λk.(((k F) one_one) snd);
      @ eight = λs.λz.(s (s (s (s (s (s (s (s z))))))));
      (fact eight)"

    let str1M =
      "@ n2 = λs.λz.(s (s z));
       @ n5 = λs.λz.(s (s (s (s (s z)))));
       @ mul = λm.λn.λs.(m (n s));
       @ n10 = ((mul n2) n5);
       @ n100 = ((mul n10) n10);
       @ n10k = ((mul n100) n100);
       @ n1M = ((mul n10k) n100); 
       n1M"
    
    // 3^(2^4) - 3^(2^4)
    let strArithm =
     "@ n2 = λs.λz.(s (s z));
      @ n3 = λs.λz.(s (s (s z)));
      @ n4 = λs.λz.(s (s (s (s z))));
      @ big = ((n2 n2) n2);
      @ pred = λn.λs.λz.(((n λg.λh.(h (g s))) λu.z) λu.u);
      @ sub = λm.λn.((n pred) m);
      ((sub big) big)"
     
    let strPearls100 =
      let sb = System.Text.StringBuilder 2000
      sb.Append "@ p0 = λx.x;\n" |> ignore
      for i = 0 to 99 do sb.Append $"@ p{i + 1} = (p{i} p{i});\n" |> ignore
      sb.Append "p100" |> ignore
      sb.ToString ()

    [<Benchmark>]
    member _.ParseAndNormalise50k () =
      let mutable node = Parser(InputOfString str50k).ReadNode ()
      normalise &node

    [<IterationSetup(Target = "Normalise50k")>]
    member _.Parse50k () = nod50k <- Parser(InputOfString str50k).ReadNode ()

    [<Benchmark>]
    member _.Normalise50k () =  normalise &nod50k

    [<Benchmark>]
    member _.ParseAndNormaliseTree15 () =
      let mutable nodeTree15 = Parser(InputOfString strTree15).ReadNode ()
      normalise &nodeTree15

    [<Benchmark>]
    member _.ParseAndNormaliseFact8 () =
      let mutable nodeFact8 = Parser(InputOfString strFact8).ReadNode ()
      normalise &nodeFact8
    
    [<Benchmark>]
    member _.ParseAndNormalise1M () =
      let mutable node1M = Parser(InputOfString str1M).ReadNode ()
      normalise &node1M

    [<Benchmark>]
    member _.ParseAndNormalisePearls100 () =
      let mutable nodePearls100 = Parser(InputOfString strPearls100).ReadNode ()
      normalise &nodePearls100

    //[<Benchmark>]
    //member _.ParseAndNormaliseArithmetic () =
    //  let mutable nodeArithm = Parser(InputOfString strArithm).ReadNode ()
    //  normalise &nodeArithm

    [<IterationCleanup>]
    member _.Cleanup () = Memory.clearHeap ()

  [<EntryPoint>]
  let main _ =
    Memory.clearHeap ()
    Check.All<Tests> (Config.Quick.WithMaxTest 1)
    BenchmarkRunner.Run<Benchmarks> () |> ignore
    //BenchmarkRunner.Run<Hoas.Benchmarks> () |> ignore
    0