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

    // Structural recursion on m: the case for a successor gets the predecessor k
    // and the result r for k.
    let private recurse m motive step start = app (EApp (Use m, motive)) [step; start]
    let private toNat = Lam ("x", nat)

    // Parigot naturals, with recursive functions that are not recursive constants.
    let parigot =
      [ decl "Nat" Star
          (Iota ("n",
            All ("P", Pi ("m", nat, Star),
              Pi ("s", Pi ("k", nat, Pi ("r", App (v "P", v "k"), App (v "P", App (c "succ", v "k")))),
                Pi ("z", App (v "P", c "zero"),
                  App (v "P", v "n"))))))
        decl "zero" nat (New (ELam ("P", Lam ("s", Lam ("z", v "z")))))
        decl "succ" (Pi ("n", nat, nat))
          (Lam ("n", New (ELam ("P", Lam ("s", Lam ("z",
            app (v "s") [v "n"; app (EApp (Use (v "n"), v "P")) [v "s"; v "z"]]))))))
        decl "pred" (Pi ("n", nat, nat))
          (Lam ("n", recurse (v "n") toNat (Lam ("k", Lam ("r", v "k"))) (c "zero")))
        decl "add" (Pi ("m", nat, Pi ("n", nat, nat)))
          (Lam ("m", Lam ("n", recurse (v "m") toNat (Lam ("k", Lam ("r", App (c "succ", v "r")))) (v "n"))))
        decl "mul" (Pi ("m", nat, Pi ("n", nat, nat)))
          (Lam ("m", Lam ("n", recurse (v "m") toNat (Lam ("k", Lam ("r", add (v "n") (v "r")))) (c "zero"))))
        decl "fact" (Pi ("n", nat, nat))
          (Lam ("n", recurse (v "n") toNat (Lam ("k", Lam ("r", mul (App (c "succ", v "k")) (v "r")))) one)) ]

    let proofs =
      [ decl "Eq" (Pi ("A", Star, Pi ("a", v "A", Pi ("b", v "A", Star))))
          (Lam ("A", Lam ("a", Lam ("b",
            All ("P", Pi ("x", v "A", Star), Pi ("p", App (v "P", v "a"), App (v "P", v "b")))))))
        decl "refl" (All ("A", Star, All ("a", v "A", eq (v "A") (v "a") (v "a"))))
          (ELam ("A", ELam ("a", ELam ("P", Lam ("p", v "p")))))
        decl "twoTimesThree" (eq nat (mul two three) (add three three))
          (Let ("six", add three three, refl nat (v "six")))
        decl "sixTimesSix"
          (Let ("six", mul two three, eq nat (mul (v "six") (v "six")) (mul (add (v "six") (v "six")) three)))
          (refl nat (mul three (mul three (add two two))))
        decl "factFour" (eq nat (App (c "fact", num 4)) (num 24)) (refl nat (num 24))
        // n + 0 = n, by induction on n.
        decl "addZero" (Pi ("n", nat, eq nat (add (v "n") (c "zero")) (v "n")))
          (Lam ("n",
            recurse (v "n") (Lam ("m", eq nat (add (v "m") (c "zero")) (v "m")))
              (Lam ("k", Lam ("ih",
                App (EApp (v "ih", Lam ("x", eq nat (App (c "succ", add (v "k") (c "zero"))) (App (c "succ", v "x")))),
                     refl nat (App (c "succ", add (v "k") (c "zero")))))))
              (refl nat (c "zero"))))
        // Type constants may be recursive.
        decl "Tower" Star (Pi ("x", nat, c "Tower")) ]

    let valid = parigot @ booleans @ proofs

    // Each of these must be rejected when added to the valid declarations.
    let invalid =
      [ decl "bad" nat Star
        decl "bad" nat (New (ELam ("P", Lam ("s", Lam ("z", v "s")))))
        decl "bad" (Pi ("n", nat, nat)) (ELam ("n", c "zero"))
        decl "bad" (All ("A", Star, Pi ("x", v "A", Star))) (ELam ("A", Lam ("x", v "A")))
        decl "bad" (eq nat (app (c "add") [one; one]) three) (refl nat two)
        decl "bad" (Pi ("n", nat, eq nat (add (v "n") (c "zero")) (v "n"))) (Lam ("n", refl nat (v "n")))
        // A term constant that refers to itself.
        decl "bad" (Pi ("m", nat, Pi ("n", nat, nat)))
          (Lam ("m", Lam ("n",
            recurse (v "m") toNat (Lam ("k", Lam ("r", App (c "succ", app (c "bad") [v "k"; v "n"])))) (v "n"))))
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

    let private a = v "A"
    let private listOf x = App (c "List", x)
    let private consNat x xs = app (EApp (c "cons", nat)) [x; xs]
    let private emptyNat = EApp (c "empty", nat)
    let private oneTwoThree = consNat one (consNat two (consNat three emptyNat))
    let private appended = app (EApp (c "append", nat)) [consNat one (consNat two emptyNat); consNat three emptyNat]

    // Parigot lists: the case for cons gets the head, the tail and the result for the tail.
    let lists =
      [ decl "List" (Pi ("A", Star, Star))
          (Lam ("A", Iota ("xs",
            All ("P", Pi ("l", listOf a, Star),
              Pi ("c", Pi ("y", a, Pi ("ys", listOf a, Pi ("r", App (v "P", v "ys"),
                         App (v "P", app (EApp (c "cons", a)) [v "y"; v "ys"])))),
                Pi ("e", App (v "P", EApp (c "empty", a)),
                  App (v "P", v "xs")))))))
        decl "cons" (All ("A", Star, Pi ("x", a, Pi ("xs", listOf a, listOf a))))
          (ELam ("A", Lam ("x", Lam ("xs", New (ELam ("P", Lam ("c", Lam ("e",
            app (v "c") [v "x"; v "xs"; app (EApp (Use (v "xs"), v "P")) [v "c"; v "e"]]))))))))
        decl "empty" (All ("A", Star, listOf a)) (ELam ("A", New (ELam ("P", Lam ("c", Lam ("e", v "e"))))))
        decl "length" (All ("A", Star, Pi ("xs", listOf a, nat)))
          (ELam ("A", Lam ("xs",
            recurse (v "xs") (Lam ("l", nat)) (Lam ("y", Lam ("ys", Lam ("r", App (c "succ", v "r"))))) (c "zero"))))
        decl "append" (All ("A", Star, Pi ("xs", listOf a, Pi ("ys", listOf a, listOf a))))
          (ELam ("A", Lam ("xs", Lam ("ys",
            recurse (v "xs") (Lam ("l", listOf a))
              (Lam ("y", Lam ("t", Lam ("r", app (EApp (c "cons", a)) [v "y"; v "r"])))) (v "ys")))))
        decl "lengthOfAppended" (eq nat (App (EApp (c "length", nat), appended)) three) (refl nat three)
        decl "appendedIs" (eq (listOf nat) appended oneTwoThree) (refl (listOf nat) oneTwoThree) ]

    // Each of these must be rejected when added to the valid declarations and the lists.
    let invalidLists =
      [ decl "bad" (eq (listOf nat) appended (consNat one (consNat two (consNat three (consNat three emptyNat)))))
          (refl (listOf nat) oneTwoThree)
        decl "bad" (listOf (c "Bool")) emptyNat ]

    let private vecOf x n = app (c "Vec") [x; n]
    let private succ n = App (c "succ", n)
    let private vcons x m h t = app (EApp (EApp (c "vcons", x), m)) [h; t]
    let private vnil x = EApp (c "vnil", x)
    let private threeTwo = vcons nat one three (vcons nat (c "zero") two (vnil nat))
    let private headOf n xs = App (EApp (EApp (c "head", nat), n), xs)

    // Returns the head in the case for vcons; the case for vnil only has to give a Top.
    let private headBody =
      ELam ("A", ELam ("n", Lam ("v",
        recurse (v "v") (Lam ("m", Lam ("w", app (c "HeadTy") [a; v "m"])))
          (ELam ("m", Lam ("y", Lam ("ys", Lam ("r", v "y"))))) (c "tt"))))

    // A type with one element, for cases that cannot occur.
    let top =
      [ decl "Top" Star (All ("X", Star, Pi ("x", v "X", v "X")))
        decl "tt" (c "Top") (ELam ("X", Lam ("x", v "x"))) ]

    // Vectors indexed by their length, with a head for the non-empty ones.
    let vectors =
      [ decl "Vec" (Pi ("A", Star, Pi ("n", nat, Star)))
          (Lam ("A", Lam ("n", Iota ("xs",
            All ("P", Pi ("m", nat, Pi ("w", vecOf a (v "m"), Star)),
              Pi ("c", All ("m", nat, Pi ("y", a, Pi ("ys", vecOf a (v "m"), Pi ("r", app (v "P") [v "m"; v "ys"],
                         app (v "P") [succ (v "m"); vcons a (v "m") (v "y") (v "ys")])))),
                Pi ("e", app (v "P") [c "zero"; vnil a],
                  app (v "P") [v "n"; v "xs"])))))))
        decl "vcons" (All ("A", Star, All ("m", nat, Pi ("x", a, Pi ("xs", vecOf a (v "m"), vecOf a (succ (v "m")))))))
          (ELam ("A", ELam ("m", Lam ("x", Lam ("xs", New (ELam ("P", Lam ("c", Lam ("e",
            app (EApp (v "c", v "m")) [v "x"; v "xs"; app (EApp (Use (v "xs"), v "P")) [v "c"; v "e"]])))))))))
        decl "vnil" (All ("A", Star, vecOf a (c "zero"))) (ELam ("A", New (ELam ("P", Lam ("c", Lam ("e", v "e"))))))
        // A for a successor, Top for zero.
        decl "HeadTy" (Pi ("A", Star, Pi ("m", nat, Star)))
          (Lam ("A", Lam ("m", recurse (v "m") (Lam ("x", Star)) (Lam ("k", Lam ("r", a))) (c "Top"))))
        decl "head" (All ("A", Star, All ("n", nat, Pi ("v", vecOf a (succ (v "n")), a)))) headBody
        decl "headOfThreeTwo" (eq nat (headOf one threeTwo) three) (refl nat three) ]

    // Each of these must be rejected when added to the valid declarations and the vectors.
    let invalidVectors =
      [ decl "bad" (eq nat (headOf one threeTwo) two) (refl nat three)
        decl "bad" nat (headOf (c "zero") (vnil nat))
        // The same head for vectors of any length.
        decl "bad" (All ("A", Star, All ("n", nat, Pi ("v", vecOf a (v "n"), a)))) headBody ]

    let private ty = c "Ty"
    let private bool = c "Bool"
    let private exprOf i = App (c "Expr", i)
    let private cases body = New (ELam ("P", Lam ("num", Lam ("pl", Lam ("boo", body)))))
    let private again x = app (EApp (Use (v x), v "P")) [v "num"; v "pl"; v "boo"]
    let private matchExpr e motive onNum onPlus onBool = app (EApp (Use e, motive)) [onNum; onPlus; onBool]
    let private sumCase = Lam ("x", Lam ("y", Lam ("rx", Lam ("ry", add (v "rx") (v "ry")))))
    let private onePlusTwo = app (c "plus") [App (c "numeral", one); App (c "numeral", two)]

    // Evaluates numerals and sums; the case for boolean only has to give a Top.
    let private evalNatBody =
      Lam ("e", matchExpr (v "e") (Lam ("j", Lam ("w", App (c "NatIf", v "j")))) (Lam ("k", v "k")) sumCase (Lam ("b", c "tt")))

    // Expressions indexed by a code for their type: a GADT.
    let expressions =
      [ decl "Ty" Star
          (Iota ("t", All ("P", Pi ("x", ty, Star),
            Pi ("n", App (v "P", c "tnat"), Pi ("b", App (v "P", c "tbool"), App (v "P", v "t"))))))
        decl "tnat" ty (New (ELam ("P", Lam ("n", Lam ("b", v "n")))))
        decl "tbool" ty (New (ELam ("P", Lam ("n", Lam ("b", v "b")))))
        // The type a code stands for.
        decl "El" (Pi ("t", ty, Star)) (Lam ("t", app (EApp (Use (v "t"), Lam ("x", Star))) [nat; bool]))
        // Nat for tnat, Top for tbool.
        decl "NatIf" (Pi ("t", ty, Star)) (Lam ("t", app (EApp (Use (v "t"), Lam ("x", Star))) [nat; c "Top"]))
        decl "Expr" (Pi ("i", ty, Star))
          (Lam ("i", Iota ("e",
            All ("P", Pi ("j", ty, Pi ("w", exprOf (v "j"), Star)),
              Pi ("num", Pi ("k", nat, app (v "P") [c "tnat"; App (c "numeral", v "k")]),
                Pi ("pl", Pi ("x", exprOf (c "tnat"), Pi ("y", exprOf (c "tnat"),
                            Pi ("rx", app (v "P") [c "tnat"; v "x"], Pi ("ry", app (v "P") [c "tnat"; v "y"],
                              app (v "P") [c "tnat"; app (c "plus") [v "x"; v "y"]])))),
                  Pi ("boo", Pi ("b", bool, app (v "P") [c "tbool"; App (c "boolean", v "b")]),
                    app (v "P") [v "i"; v "e"])))))))
        decl "numeral" (Pi ("k", nat, exprOf (c "tnat"))) (Lam ("k", cases (App (v "num", v "k"))))
        decl "plus" (Pi ("x", exprOf (c "tnat"), Pi ("y", exprOf (c "tnat"), exprOf (c "tnat"))))
          (Lam ("x", Lam ("y", cases (app (v "pl") [v "x"; v "y"; again "x"; again "y"]))))
        decl "boolean" (Pi ("b", bool, exprOf (c "tbool"))) (Lam ("b", cases (App (v "boo", v "b"))))
        decl "eval" (All ("t", ty, Pi ("e", exprOf (v "t"), App (c "El", v "t"))))
          (ELam ("t", Lam ("e",
            matchExpr (v "e") (Lam ("j", Lam ("w", App (c "El", v "j")))) (Lam ("k", v "k")) sumCase (Lam ("b", v "b")))))
        decl "evalNat" (Pi ("e", exprOf (c "tnat"), nat)) evalNatBody
        decl "evalOnePlusTwo" (eq nat (App (EApp (c "eval", c "tnat"), onePlusTwo)) three) (refl nat three)
        decl "evalTrue" (eq bool (App (EApp (c "eval", c "tbool"), App (c "boolean", c "true"))) (c "true"))
          (refl bool (c "true"))
        decl "evalNatOnePlusTwo" (eq nat (App (c "evalNat", onePlusTwo)) three) (refl nat three) ]

    // Each of these must be rejected when added to the valid declarations, top and the expressions.
    let invalidExpressions =
      [ decl "bad" nat (App (c "evalNat", App (c "boolean", c "true")))
        decl "bad" (exprOf (c "tnat")) (app (c "plus") [App (c "numeral", one); App (c "boolean", c "true")])
        // The same evaluator for expressions of any type.
        decl "bad" (All ("t", ty, Pi ("e", exprOf (v "t"), nat))) (ELam ("t", evalNatBody)) ]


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
    static member ``13. Self: Parigot naturals: computation and a proof by induction.`` () =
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

    [<Property>]
    static member ``15. Self: Parigot lists with length and append.`` () =
      let decls = SelfExamples.valid @ SelfExamples.lists
      let accepted = (Self.checkDecls decls = Ok ())
      let rejected d =
        Memory.clearHeap ()
        match Self.checkDecls (decls @ [d]) with
        | Ok () -> false
        | Error _ -> true
      Tests.ClearEq (accepted && List.forall rejected SelfExamples.invalidLists)

    [<Property>]
    static member ``16. Self: vectors indexed by length, with a head for non-empty ones.`` () =
      let decls = SelfExamples.valid @ SelfExamples.top @ SelfExamples.vectors
      let accepted = (Self.checkDecls decls = Ok ())
      let rejected d =
        Memory.clearHeap ()
        match Self.checkDecls (decls @ [d]) with
        | Ok () -> false
        | Error _ -> true
      Tests.ClearEq (accepted && List.forall rejected SelfExamples.invalidVectors)

    [<Property>]
    static member ``17. Self: expressions indexed by a code for their type.`` () =
      let decls = SelfExamples.valid @ SelfExamples.top @ SelfExamples.expressions
      let accepted = (Self.checkDecls decls = Ok ())
      let rejected d =
        Memory.clearHeap ()
        match Self.checkDecls (decls @ [d]) with
        | Ok () -> false
        | Error _ -> true
      Tests.ClearEq (accepted && List.forall rejected SelfExamples.invalidExpressions)
    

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