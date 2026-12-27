module FSharpPlus.Tests.Data

open System
open NUnit.Framework
open FsCheck
open FsCheck.FSharp
open FsCheck.FSharp.GenBuilder
open FSharpPlus
open FSharpPlus.Data
module GenHelpers = // FSharpx.Collections extension of Gen
    let listInt n  = FsCheck.FSharp.Gen.listOfLength n (FsCheck.FSharp.ArbMap.generate<int> FsCheck.FSharp.ArbMap.defaults)
    let listObj n  = FsCheck.FSharp.Gen.listOfLength n (FsCheck.FSharp.ArbMap.generate<obj> FsCheck.FSharp.ArbMap.defaults)
    let listString n  = FsCheck.FSharp.Gen.listOfLength n (FsCheck.FSharp.ArbMap.generate<string> FsCheck.FSharp.ArbMap.defaults)
    let length1thru12 = FsCheck.FSharp.Gen.choose (1, 12)
    let length2thru12 = FsCheck.FSharp.Gen.choose (2, 12)
let fsCheck s x = Check.One(Config.QuickThrowOnFailure.WithName s, x)


// tests from FSharpx.Collections DList
let shouldEqual (x: 't) (y: 't) = Assert.That (y, Is.EqualTo x)
let shoulSeqEqual (x: 't) (y: 't) = Assert.That (y, Is.EqualTo x)
let shouldThrow (exnT: Type) (x: unit -> unit) = Assert.Throws(exnT, TestDelegate (x)) |> ignore

// ZipList is commented out of FSharpPlus.fsproj, so these checks stay disabled until it is re-enabled.
(*
module ZipListTests =

    module Alternative =
        let _123andZeroesToTheInfinite = ZipList [1;2;3] <|> result 0
        let _ZeroesToTheInfiniteAnd123 = result 0 <|> ZipList [1;2;3]
        ()
*)

module DList =

    module Monoid =        
        let _Empty: DList<int> = DList.empty
        let _Zero: DList<int> = zero
        let _42: DList<int> = DList.ofSeq [4] + DList.ofSeq [2]

    let emptyDList: DList<int> = DList.empty

    let enDListThruList l q =
        let rec loop (q': 'a DList) (l': 'a list) = 
            match l' with
            | hd :: [] -> q'.Add hd
            | hd :: tl -> loop (q'.Add hd) tl
            | [] -> q'
            
        loop q l

    //DList
    (*
    non-IDList generators from random ofList
    *)
    let DListOfListGen =
        gen {   let! n = GenHelpers.length2thru12
                let! x = GenHelpers.listInt n
                return ( (DList.ofSeq x), x) }
    (*
    IDList generators from random ofSeq and/or add elements from random list 
    *)
    let DListIntGen =
        gen {   let! n = GenHelpers.length1thru12
                let! n2 = GenHelpers.length2thru12
                let! x =  GenHelpers.listInt n
                let! y =  GenHelpers.listInt n2
                return ( (DList.ofSeq x |> enDListThruList y), (x @ y) ) }

    let DListIntOfSeqGen =
        gen {   let! n = GenHelpers.length1thru12
                let! x = GenHelpers.listInt n
                return ( (DList.ofSeq x), x) }

    let DListIntAddGen =
        gen {   let! n = GenHelpers.length1thru12
                let! x = GenHelpers.listInt n
                return ( (DList.empty |> enDListThruList x), x) }

    let DListObjGen =
        gen {   let! n = GenHelpers.length2thru12
                let! n2 = GenHelpers.length1thru12
                let! x =  GenHelpers.listObj n
                let! y =  GenHelpers.listObj n2
                return ( (DList.ofSeq x |> enDListThruList y), (x @ y) ) }

    let DListStringGen =
        gen {   let! n = GenHelpers.length1thru12
                let! n2 = GenHelpers.length2thru12
                let! x =  GenHelpers.listString n
                let! y =  GenHelpers.listString n2
                return ( (DList.ofSeq x |> enDListThruList y), (x @ y) ) }

    // NUnit TestCaseSource does not understand array of tuples at runtime
    let intGens start =
        let v = Array.create 3 (box (DListIntGen, "DList"))
        v.[1] <- box (FsCheck.FSharp.Gen.where (fun (_, (l: int list)) -> l.Length >= start) DListIntOfSeqGen, "DList OfSeq")
        v.[2] <- box (FsCheck.FSharp.Gen.where (fun (_, (l: int list)) -> l.Length >= start) DListIntAddGen, "DList addDList")
        v

    let intGensStart1 =
        intGens 1  //this will accept all

    let intGensStart2 =
        intGens 2 // this will accept 11 out of 12

    [<Test>]
    let ``allow to tail to work`` () =
        emptyDList |> DList.add 1 |> DList.tail |> DList.isEmpty |> shouldEqual true

    [<Test>]
    let ``add to work`` () =
        emptyDList |> DList.add 1 |> DList.add 2 |> DList.isEmpty |> shouldEqual false

    [<Test>]
    let ``cons to work`` () =
        emptyDList |> DList.cons 1 |> DList.cons 2 |> DList.length |> shouldEqual 2

    [<Test>]
    let ``allow to cons and add to work`` () =
        emptyDList |> DList.cons 1 |> DList.cons 2 |> DList.add 3 |> DList.length |> shouldEqual 3

    [<Test>]
    let ``empty DList should be empty`` () =
        emptyDList |> DList.isEmpty |> shouldEqual true

    [<Test>]
    let ``fail if there is no head in the DList`` () =
        (fun () -> emptyDList |> DList.head |> ignore) |> shouldThrow typeof<System.Exception>

    [<Test>]
    let ``fail if there is no tail in the DList`` () =
        (fun () -> emptyDList |> DList.tail |> ignore) |> shouldThrow typeof<System.Exception>

    [<Test>]
    let ``fold matches build list rev`` () =

        fsCheck "DList" (Prop.forAll (Arb.fromGen DListIntGen) 
            (fun ((q :DList<int>), (l : int list)) -> q |> DList.fold (fun (l' : int list) (elem : int) -> elem::l') [] = (List.rev l) ))
                  
        fsCheck "DList OfSeq" (Prop.forAll (Arb.fromGen DListIntOfSeqGen) 
            (fun ((q :DList<int>), (l : int list)) -> q |> DList.fold (fun (l' : int list) (elem : int) -> elem::l') [] = (List.rev l) ))

        fsCheck "DList Add" (Prop.forAll (Arb.fromGen DListIntAddGen) 
             (fun ((q :DList<int>), (l : int list)) -> q |> DList.fold (fun (l' : int list) (elem : int) -> elem::l') [] = (List.rev l) ))

    [<Test>]
    let ``foldBack matches build list`` () =

        fsCheck "DList" (Prop.forAll (Arb.fromGen DListIntGen) 
            (fun ((q :DList<int>), (l : int list)) -> DList.foldBack (fun (elem : int) (l' : int list) -> elem::l') q [] = l ))
                  
        fsCheck "DList OfSeq" (Prop.forAll (Arb.fromGen DListIntOfSeqGen) 
            (fun ((q :DList<int>), (l : int list)) -> DList.foldBack (fun (elem : int) (l' : int list) -> elem::l') q [] = l ))

        fsCheck "DList Add" (Prop.forAll (Arb.fromGen DListIntAddGen) 
             (fun ((q :DList<int>), (l : int list)) -> DList.foldBack (fun (elem : int) (l' : int list) -> elem::l') q [] = l ))

    [<Test>]
    let ``foldBack matches build list 2`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"]
        let lq = DList.foldBack (fun (elem : string) (l' : string list) -> elem::l') q []
        lq |> shouldEqual (DList.toList q)

    [<Test>]
    let ``fold matches build list rev 2`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"]
        let lq = DList.fold (fun (l' : string list) (elem : string) -> elem::l') [] q
        lq |> shouldEqual (List.rev (DList.toList q))

    [<Test>]
    [<TestCaseSource("intGensStart1")>]
    let ``get head from DList`` (x: obj) =
        let genAndName = unbox x 
        fsCheck (snd genAndName) (Prop.forAll (Arb.fromGen (fst genAndName)) (fun (q : DList<int>, l) -> (DList.head q) = (List.item 0 l) ))

    [<Test>]
    [<TestCaseSource("intGensStart1")>]
    let ``get head from DList safely`` (x: obj) =
        let genAndName = unbox x 
        fsCheck (snd genAndName) (Prop.forAll (Arb.fromGen (fst genAndName)) (fun (q : DList<int>, l) -> (DList.tryHead q).Value = (List.item 0 l) ))

    [<Test>]
    [<TestCaseSource("intGensStart2")>]
    let ``get tail from DList`` (x: obj) =
        let genAndName = unbox x 
        fsCheck (snd genAndName) (Prop.forAll (Arb.fromGen (fst genAndName)) (fun ((q : DList<int>), l) -> q.Tail.Head = (List.item 1 l) ))

    [<Test>]
    [<TestCaseSource("intGensStart2")>]
    let ``get tail from DList safely`` (x: obj) =
        let genAndName = unbox x 
        fsCheck (snd genAndName) (Prop.forAll (Arb.fromGen (fst genAndName)) (fun (q : DList<int>, l) -> q.TryTail.Value.Head = (List.item 1 l) ))

    [<Test>]
    let ``give None if there is no head in the DList`` () =
        emptyDList |> DList.tryHead |> shouldEqual None

    [<Test>]
    let ``give None if there is no tail in the DList`` () =
        emptyDList |> DList.tryTail |> shouldEqual None

    [<Test>]
    [<TestCaseSource("intGensStart1")>]
    let ``int DList builds and serializes`` (x: obj) =
        let genAndName = unbox x 
        fsCheck (snd genAndName) (Prop.forAll (Arb.fromGen (fst genAndName)) (fun (q : DList<int>, l) -> q |> Seq.toList = l ))

    [<Test>]
    let ``obj DList builds and serializes`` () =
        fsCheck "obj DList" (Prop.forAll (Arb.fromGen DListObjGen) (fun (q : DList<obj>, l) -> q |> Seq.toList = l ))

    [<Test>]
    let ``string DList builds and serializes`` () =
        fsCheck "string DList" (Prop.forAll (Arb.fromGen DListStringGen) (fun (q : DList<string>, l) -> q |> Seq.toList = l ))

    [<Test>]
    let ``TryUncons wind-down to None`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"] 

        let rec loop (q' : DList<string>) = 
            match (q'.TryUncons) with
            | Some(hd, tl) ->  loop tl
            | None -> ()

        loop q

        true |> shouldEqual true

    [<Test>]
    let ``Uncons wind-down to None`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"] 

        let rec loop (q' : DList<string>) = 
            match (q'.Uncons) with
            | hd, tl when tl.IsEmpty -> ()
            | hd, tl ->  loop tl

        loop q

        true |> shouldEqual true

    [<Test>]
    let ``test length should return 6`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"] 
        DList.length q |> shouldEqual 6

    [<Test>]
    let ``singleton length 1`` () =
        DList.singleton 1 |> DList.length |> shouldEqual 1

    [<Test>]
    let ``empty length 0`` () =
        (DList.empty: DList<int>) |> DList.length |> shouldEqual 0

    [<Test>]
    let ``test ofSeq should create a DList from a list`` () =
        let test = [ for i in 0..4 -> i ]
        let x = DList.ofSeq test 
        x :> seq<_> |> shouldEqual (List.toSeq test) 

    [<Test>]
    let ``test ofSeq should create a DList from an array`` () =
        let test = [| for i in 0..4 -> i |]
        DList.ofSeq test :> seq<_> |> shouldEqual (Array.toSeq test) 

    [<Test>]
    let ``test singleton should return a Unit containing the solo value`` () =
        DList.singleton 1 |> DList.head |> shouldEqual 1

    [<Test>]
    let ``test append should join two DLists together`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"]
        let q2 = DList.ofSeq ["1";"2";"3";"4";"5";"6"]
        let q3 = DList.append q q2
        q3 |> DList.length |> shouldEqual 12
        q3 |> DList.head |> shouldEqual "f"

    [<Test>]
    let ``test toSeq`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"] 
        List.ofSeq (DList.toSeq q) |> shouldEqual ["f";"e";"d";"c";"b";"a"]

    [<Test>]
    let ``test toList`` () =
        let q = DList.ofSeq ["f";"e";"d";"c";"b";"a"] 
        DList.toList q |> shouldEqual ["f";"e";"d";"c";"b";"a"]

    [<Test>]
    let ``structural equality`` () =

        let l1 = DList.ofSeq [1..100]
        let l2 = DList.ofSeq [1..100]

        l1 = l2 |> shouldEqual true

        let l3 = DList.ofSeq [1..99] |> DList.add 7

        l1 = l3 |> shouldEqual false

    [<Test>]
    let ``get [i]`` () =
        let l1 = [1..100]
                 |> List.map string
                 |>  DList.ofSeq
        for i1 in [0..99] do
            let v= string (i1+1)
            shouldEqual v l1.[i1]

    let assertThrowsIndexOutOfRange fn = Assert.Throws<System.IndexOutOfRangeException> (fun () -> fn () |> ignore) |> ignore
    [<Test>]
    let ``get [i] outside of range`` () =
        let l1 = [1..100]
                 |> List.map string
                 |>  DList.ofSeq
        assertThrowsIndexOutOfRange (fun _ -> l1.[100])
        assertThrowsIndexOutOfRange (fun _ -> l1.[-1])

// Not named NonEmptyList: that would hide the library module used by transpose below.
module NonEmptyListTests =
    let nonEmptyList = NonEmptyList.create 1 []

    let NonEmptyListIntOfSeqGen =
        gen {   let! n = GenHelpers.length1thru12
                let! x = GenHelpers.listInt n
                return ( (NonEmptyList.ofList x), x) }

    let TwoNonEmptyListIntOfSeqGen =
        gen {   let! n1 = GenHelpers.length1thru12
                let! x1 = GenHelpers.listInt n1
                let! n2 = GenHelpers.length1thru12
                let! x2 = GenHelpers.listInt n2
                return ((NonEmptyList.ofList x1, NonEmptyList.ofList x2), (x1, x2)) }

    let NonEmptyListStringGen =
        gen {   let! n = GenHelpers.length1thru12
                let! n2 = GenHelpers.length2thru12
                let! x =  GenHelpers.listString n
                let! y =  GenHelpers.listString n2
                return ( (NonEmptyList.ofList x ++ NonEmptyList.ofList y), (x @ y) ) }

    [<Test>]
    let ``cons works`` () =
        nonEmptyList |> NonEmptyList.cons 2 |> NonEmptyList.toList |> shoulSeqEqual [2;1]

    [<Test>]
    let ``zip `` () =
        nonEmptyList |> NonEmptyList.zip nonEmptyList |> NonEmptyList.toList |> shoulSeqEqual [(1,1)]
    
    [<Test>]
    let zipShortest () =
        let nonEmptyList' = nonEmptyList |> NonEmptyList.cons 2
        nonEmptyList |> NonEmptyList.zipShortest nonEmptyList' |> NonEmptyList.toList |> shoulSeqEqual [(2,1)]

    [<Test>]
    let ``get head from NonEmptyList`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun (q : NonEmptyList<int>, l) -> (NonEmptyList.head q) = (List.item 0 l) ))

    [<Test>]
    let ``get tail from NonEmptyList`` () =
        let atLeastOfLengthTwo (_,l) = List.length l >= 2
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen |> Arb.filter atLeastOfLengthTwo) (fun ((q : NonEmptyList<int>), l) -> (NonEmptyList.tail q |> NonEmptyList.toList) = (List.tail l) ))

    [<Test>]
    let ``get length of NonEmptyList`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun ((q : NonEmptyList<int>), l) -> q.Length = (List.length l) ))

    [<Test>]
    let ``int NonEmptyList builds and serializes`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun (q : NonEmptyList<int>, l) -> q |> Seq.toList = l ))

    [<Test>]
    let ``string NonEmptyList builds and serializes`` () =
        fsCheck "string NonEmptyList" (Prop.forAll (Arb.fromGen NonEmptyListStringGen) (fun (q : NonEmptyList<string>, l) -> q |> Seq.toList = l ))

    [<Test>]
    let ``toArray`` () =
        fsCheck "string NonEmptyList" (Prop.forAll (Arb.fromGen NonEmptyListStringGen) (fun (q : NonEmptyList<string>, l) -> q |> NonEmptyList.toArray = List.toArray l ))

    [<Test>]
    let ``map on non empty list should equal map on list`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun (q : NonEmptyList<int>, l) -> (q |> NonEmptyList.map string |> NonEmptyList.toList) = (l |> List.map string)))

    [<Test>]
    let ``map2Shortest on non empty list should equal map2Shortest on list`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen TwoNonEmptyListIntOfSeqGen) (fun ((nel1, nel2), (l1, l2)) ->
            (NonEmptyList.map2Shortest (+) nel1 nel2 |> NonEmptyList.toList) = (List.map2Shortest (+) l1 l2)))
        
    [<Test>]
    let ``mapi on non empty list should equal mapi on list`` () =
        let mapOp a b = sprintf "%d-%d" a b
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun (q : NonEmptyList<int>, l) -> (q |> NonEmptyList.mapi mapOp |> NonEmptyList.toList) = (l |> List.mapi mapOp)))
        
    [<Test>]
    let ``append works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let result = NonEmptyList.append list1 list2
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 3; 4; 5; 6]))
    
    [<Test>]
    let ``choose works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.choose (fun x -> if x % 2 = 0 then Some (x * 2) else None) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [8]))
    
    [<Test>]
    let ``collect works`` () =
        let list = NonEmptyList.create 1 [2; 3]
        let result = NonEmptyList.collect (fun x -> NonEmptyList.create x [x * 2]) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 2; 4; 3; 6]))
    
    [<Test>]
    let ``concat works`` () =
        let lists = NonEmptyList.create (NonEmptyList.create 1 [2]) [NonEmptyList.create 3 [4]; NonEmptyList.create 5 [6]]
        let result = NonEmptyList.concat lists
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 3; 4; 5; 6]))
    
    [<Test>]
    let ``contains works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.contains 3 list
        Assert.That(result, Is.True)
    
    [<Test>]
    let ``distinct works`` () =
        fsCheck "list of int" (Prop.forAll (Arb.fromGen NonEmptyListIntOfSeqGen) (fun (q, l) -> 
            (q |> NonEmptyList.distinct |> NonEmptyList.toList) = (l |> List.distinct)))
    
    [<Test>]
    let ``exists works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.exists (fun x -> x = 3) list
        Assert.That(result, Is.True)
    
    [<Test>]
    let ``filter works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.filter (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 2 [4]))
    
    [<Test>]
    let ``find works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.find (fun x -> x = 3) list
        Assert.That(result, Is.EqualTo(3))
    
    [<Test>]
    let ``findIndex works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.findIndex (fun x -> x = 3) list
        Assert.That(result, Is.EqualTo(2))
    
    [<Test>]
    let ``fold works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.fold (+) 0 list
        Assert.That(result, Is.EqualTo(10))
    
    [<Test>]
    let ``foldBack works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.foldBack (+) list 0
        Assert.That(result, Is.EqualTo(10))
    
    [<Test>]
    let ``forall works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.forall (fun x -> x > 0) list
        Assert.That(result, Is.True)
    
    [<Test>]
    let ``groupBy works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4; 5]
        let result = NonEmptyList.groupBy (fun x -> x % 2) list
        let expected = NonEmptyList.create (1, NonEmptyList.create 1 [3; 5]) [(0, NonEmptyList.create 2 [4])]
        Assert.That(result, Is.EqualTo(expected))

    [<Test>]
    let ``indexed works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.indexed list
        Assert.That(result, Is.EqualTo(NonEmptyList.create (0, 1) [(1, 2); (2, 3); (3, 4)]))
    
    [<Test>]
    let ``init works`` () =
        let result = NonEmptyList.init 4 (fun i -> i * 2)
        Assert.That(result, Is.EqualTo(NonEmptyList.create 0 [2; 4; 6]))
    
    [<Test>]
    let ``insertAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.insertAt 2 99 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 99; 3; 4]))
    
    [<Test>]
    let ``insertManyAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.insertManyAt 2 [99; 100] list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 99; 100; 3; 4]))
    
    [<Test>]
    let ``item works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.item 2 list
        Assert.That(result, Is.EqualTo(3))
    
    [<Test>]
    let ``iter works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let mutable sum = 0
        NonEmptyList.iter (fun x -> sum <- sum + x) list
        Assert.That(sum, Is.EqualTo(10))
    
    [<Test>]
    let ``iter2 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let mutable sum = 0
        NonEmptyList.iter2 (fun x y -> sum <- sum + x + y) list1 list2
        Assert.That(sum, Is.EqualTo(21))
    
    [<Test>]
    let ``iteri works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let mutable sum = 0
        NonEmptyList.iteri (fun i x -> sum <- sum + i + x) list
        Assert.That(sum, Is.EqualTo(16))
    
    [<Test>]
    let ``iteri2 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let mutable sum = 0
        NonEmptyList.iteri2 (fun i x y -> sum <- sum + i + x + y) list1 list2
        Assert.That(sum, Is.EqualTo(24))
    
    [<Test>]
    let ``last works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.last list
        Assert.That(result, Is.EqualTo(4))
    
    [<Test>]
    let ``map2 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let result = NonEmptyList.map2 (fun x y -> x + y) list1 list2
        Assert.That(result, Is.EqualTo(NonEmptyList.create 5 [7; 9]))
    
    [<Test>]
    let ``map3 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let list3 = NonEmptyList.create 7 [8; 9]
        let result = NonEmptyList.map3 (fun x y z -> x + y + z) list1 list2 list3
        Assert.That(result, Is.EqualTo(NonEmptyList.create 12 [15; 18]))
    
    [<Test>]
    let ``mapFold works`` () =
        let list = NonEmptyList.create 1 [2; 3]
        let result, state = NonEmptyList.mapFold (fun acc x -> (x * 2, acc + x)) 0 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 2 [4; 6]))
        Assert.That(state, Is.EqualTo(6))
    
    [<Test>]
    let ``mapFoldBack works`` () =
        let list = NonEmptyList.create 1 [2; 3]
        let result, state = NonEmptyList.mapFoldBack (fun x acc -> (x * 2, acc + x)) list 0
        Assert.That(result, Is.EqualTo(NonEmptyList.create 2 [4; 6]))
        Assert.That(state, Is.EqualTo(6))
    
    [<Test>]
    let ``mapi works`` () =
        let list = NonEmptyList.create 1 [2; 3]
        let result = NonEmptyList.mapi (fun i x -> i + x) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [3; 5]))
    
    [<Test>]
    let ``mapi2 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 4 [5; 6]
        let result = NonEmptyList.mapi2 (fun i x y -> i + x + y) list1 list2
        Assert.That(result, Is.EqualTo(NonEmptyList.create 5 [8; 11]))
    
    [<Test>]
    let ``max works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.max list
        Assert.That(result, Is.EqualTo(4))
    
    [<Test>]
    let ``maxBy works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.maxBy (fun x -> -x) list
        Assert.That(result, Is.EqualTo(1))
    
    [<Test>]
    let ``min works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.min list
        Assert.That(result, Is.EqualTo(1))
    
    [<Test>]
    let ``minBy works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.minBy (fun x -> -x) list
        Assert.That(result, Is.EqualTo(4))
    
    [<Test>]
    let ``pairwise works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.pairwise list
        Assert.That(result, Is.EqualTo(NonEmptyList.create (1, 2) [(2, 3); (3, 4)]))
    
    [<Test>]
    let ``partition works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result1, result2 = NonEmptyList.partition (fun x -> x % 2 = 0) list
        Assert.That(result1, Is.EqualTo([2; 4]))
        Assert.That(result2, Is.EqualTo([1; 3]))
    
    [<Test>]
    let ``permute works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.permute (fun i -> (i + 1) % 4) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [1; 2; 3]))
    
    [<Test>]
    let ``pick works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.pick (fun x -> if x % 2 = 0 then Some (x * 2) else None) list
        Assert.That(result, Is.EqualTo(4))
    
    [<Test>]
    let ``removeAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.removeAt 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 4]))
    
    [<Test>]
    let ``removeManyAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.removeManyAt 1 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [4]))
    
    [<Test>]
    let ``replicate works`` () =
        let result = NonEmptyList.replicate 4 99
        Assert.That(result, Is.EqualTo(NonEmptyList.create 99 [99; 99; 99]))
    
    [<Test>]
    let ``rev works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.rev list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [3; 2; 1]))
    
    [<Test>]
    let ``scan works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.scan (+) 0 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 0 [1; 3; 6; 10]))
    
    [<Test>]
    let ``scanBack works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.scanBack (+) list 0
        Assert.That(result, Is.EqualTo(NonEmptyList.create 10 [9; 7; 4; 0]))
    
    [<Test>]
    let ``singleton works`` () =
        let result = NonEmptyList.singleton 99
        Assert.That(result, Is.EqualTo(NonEmptyList.create 99 []))
    
    [<Test>]
    let ``skip works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.skip 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 3 [4]))
    
    [<Test>]
    let ``skipWhile works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.skipWhile (fun x -> x < 3) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 3 [4]))
    
    [<Test>]
    let ``sort works`` () =
        let list = NonEmptyList.create 3 [1; 4; 2]
        let result = NonEmptyList.sort list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 3; 4]))
    
    [<Test>]
    let ``sortBy works`` () =
        let list = NonEmptyList.create 3 [1; 4; 2]
        let result = NonEmptyList.sortBy (fun x -> -x) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [3; 2; 1]))
    
    [<Test>]
    let ``sortByDescending works`` () =
        let list = NonEmptyList.create 3 [1; 4; 2]
        let result = NonEmptyList.sortByDescending id list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [3; 2; 1]))
    
    [<Test>]
    let ``sortDescending works`` () =
        let list = NonEmptyList.create 3 [1; 4; 2]
        let result = NonEmptyList.sortDescending list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 4 [3; 2; 1]))
    
    [<Test>]
    let ``sortWith works`` () =
        let list = NonEmptyList.create 3 [1; 4; 2]
        let result = NonEmptyList.sortWith compare list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 3; 4]))
    
    [<Test>]
    let ``splitAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result1, result2 = NonEmptyList.splitAt 2 list
        Assert.That(result1, Is.EqualTo(NonEmptyList.create 1 [2]))
        Assert.That(result2, Is.EqualTo(NonEmptyList.create 3 [4]))
    
    [<Test>]
    let ``splitInto works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4; 5]
        let result = NonEmptyList.splitInto 2 list
        let expected = NonEmptyList.create (NonEmptyList.create 1 [2; 3]) [NonEmptyList.create 4 [5]]
        shoulSeqEqual expected result
    
    [<Test>]
    let ``sum works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.sum list
        Assert.That(result, Is.EqualTo(10))
    
    [<Test>]
    let ``sumBy works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.sumBy (fun x -> x * 2) list
        Assert.That(result, Is.EqualTo(20))
    
    [<Test>]
    let ``tail works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tail list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 2 [3; 4]))
    
    [<Test>]
    let ``take works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.take 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2]))
    
    [<Test>]
    let ``takeWhile works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.takeWhile (fun x -> x < 3) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2]))
    
    // TODO v2: NonEmptyList.transpose does not resolve in the test build; re-enable once fixed.
    // [<Test>]
    // let ``transpose works`` () =
    //     let list = NonEmptyList.create (NonEmptyList.create 1 [2]) [NonEmptyList.create 3 [4]]
    //     let result = NonEmptyList.transpose list
    //     Assert.That(result, Is.EqualTo(NonEmptyList.create (NonEmptyList.create 1 [3]) [NonEmptyList.create 2 [4]]))
    
    [<Test>]
    let ``truncate works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.truncate 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2]))
    
    [<Test>]
    let ``tryExactlyOne works`` () =
        let list = NonEmptyList.create 1 []
        let result = NonEmptyList.tryExactlyOne list
        Assert.That(result, Is.EqualTo(Some 1))
    
    [<Test>]
    let ``tryFind works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryFind (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(Some 2))
    
    [<Test>]
    let ``tryFindBack works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryFindBack (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(Some 4))
    
    [<Test>]
    let ``tryFindIndex works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryFindIndex (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(Some 1))
    
    [<Test>]
    let ``tryFindIndexBack works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryFindIndexBack (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(Some 3))
    
    [<Test>]
    let ``tryItem works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryItem 2 list
        Assert.That(result, Is.EqualTo(Some 3))
    
    [<Test>]
    let ``tryLast works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryLast list
        Assert.That(result, Is.EqualTo(Some 4))
    
    [<Test>]
    let ``tryPick works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.tryPick (fun x -> if x % 2 = 0 then Some (x * 2) else None) list
        Assert.That(result, Is.EqualTo(Some 4))
    
    [<Test>]
    let ``unfold works`` () =
        let result = NonEmptyList.unfold (fun state -> if state > 3 then None else Some (state, state + 1)) 0
        Assert.That(result, Is.EqualTo(NonEmptyList.create 0 [1; 2; 3]))
    
    [<Test>]
    let ``unzip works`` () =
        let list = NonEmptyList.create (1, 'a') [(2, 'b'); (3, 'c')]
        let result1, result2 = NonEmptyList.unzip list
        Assert.That(result1, Is.EqualTo(NonEmptyList.create 1 [2; 3]))
        Assert.That(result2, Is.EqualTo(NonEmptyList.create 'a' ['b'; 'c']))
    
    [<Test>]
    let ``unzip3 works`` () =
        let list = NonEmptyList.create (1, 'a', true) [(2, 'b', false); (3, 'c', true)]
        let result1, result2, result3 = NonEmptyList.unzip3 list
        Assert.That(result1, Is.EqualTo(NonEmptyList.create 1 [2; 3]))
        Assert.That(result2, Is.EqualTo(NonEmptyList.create 'a' ['b'; 'c']))
        Assert.That(result3, Is.EqualTo(NonEmptyList.create true [false; true]))
    
    [<Test>]
    let ``updateAt works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.updateAt 2 99 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 1 [2; 99; 4]))
    
    [<Test>]
    let ``where works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.where (fun x -> x % 2 = 0) list
        Assert.That(result, Is.EqualTo(NonEmptyList.create 2 [4]))
    
    [<Test>]
    let ``windowed works`` () =
        let list = NonEmptyList.create 1 [2; 3; 4]
        let result = NonEmptyList.windowed 2 list
        Assert.That(result, Is.EqualTo(NonEmptyList.create (NonEmptyList.create 1 [2]) [NonEmptyList.create 2 [3]; NonEmptyList.create 3 [4]]))
    
    [<Test>]
    let ``zip works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 'a' ['b'; 'c']
        let result = NonEmptyList.zip list1 list2
        Assert.That(result, Is.EqualTo(NonEmptyList.create (1, 'a') [(2, 'b'); (3, 'c')]))
    
    [<Test>]
    let ``zip3 works`` () =
        let list1 = NonEmptyList.create 1 [2; 3]
        let list2 = NonEmptyList.create 'a' ['b'; 'c']
        let list3 = NonEmptyList.create true [false; true]
        let result = NonEmptyList.zip3 list1 list2 list3
        Assert.That(result, Is.EqualTo(NonEmptyList.create (1, 'a', true) [(2, 'b', false); (3, 'c', true)]))
    
module MultiMap =
    [<Test>]
    let ``monoid works`` () =
        MultiMap.ofList [1, 'a'; 3, 'b'] ++ MultiMap.ofList [1, 'c'; 5, 'd'; 6, 'e'] |> shoulSeqEqual (MultiMap.ofList [1, 'a'; 1, 'c'; 3, 'b'; 5, 'd'; 6, 'e'])