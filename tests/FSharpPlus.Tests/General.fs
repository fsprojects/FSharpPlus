namespace FSharpPlus.Tests

#nowarn "686"

open System
open System.Collections.ObjectModel
open FSharpPlus
open FSharpPlus.Data
open FSharpPlus.Control
open NUnit.Framework
open Helpers
// TODO v2
// open FSharpPlus.Math.Applicative
// open CSharpLib

type WrappedMapA<'K,'V when 'K : comparison> = WrappedMapA of Map<'K,'V> with
    static member ToMap (WrappedMapA m) = m
    static member inline TraverseIndexed (WrappedMapA m, f) =
        SideEffects.add "Using WrappedMapA's TraverseIndexed"
        WrappedMapA <!> (traversei f m : ^__)
module WrappedMapA=
    let inline ofList l = Map.ofList l |> WrappedMapA

type WrappedListA<'s> = WrappedListA of 's list with
    static member ToSeq (WrappedListA lst) = SideEffects.add "Using WrappedListA's ToSeq"; List.toSeq lst
    static member OfSeq lst = WrappedListA (Seq.toList lst)
    static member TryItem (i, WrappedListA x) = List.tryItem i x
    static member TryParse x =
        if x = "[1;2;3]" then Some (WrappedListA [1;2;3])
        else None
    static member Exists (x, f) =
        SideEffects.add "Using WrappedListA's Exists"
        let (WrappedListA lst) = x
        List.exists f lst
    static member Pick (x, f) =
        SideEffects.add "Using WrappedListA's Pick"
        let (WrappedListA lst) = x
        List.pick f lst
    static member Min x =
        SideEffects.add "Using WrappedListA's Min"
        let (WrappedListA lst) = x
        List.min lst
    static member MaxBy (x, f) =
        SideEffects.add "Using WrappedListA's MaxBy"
        let (WrappedListA lst) = x
        List.maxBy f lst
    member this.Length =
        SideEffects.add "Using WrappedListA's Length"
        let (WrappedListA lst) = this
        List.length lst

type WrappedListB<'s> = WrappedListB of 's list with
    static member Return x = WrappedListB [x]
    static member (+) (WrappedListB l, WrappedListB x) = WrappedListB (l @ x)
    // TODO v2: FS3559 implicit obj inference
    // static member Zero = WrappedListB List.empty
    static member ToSeq (WrappedListB lst)     = List.toSeq lst
    static member FoldBack (WrappedListB x, f, z) = List.foldBack f x z

type WrappedListB'<'s> = WrappedListB' of 's list with // Same as B but without clean signatures
    static member Return   (_:WrappedListB'<'a>, _:Return ) = fun (x:'a)     -> WrappedListB' [x]
    static member (+)      (WrappedListB' l, WrappedListB' x) = WrappedListB' (l @ x)
    static member Zero     (_:WrappedListB'<'a>, _:Zero) = WrappedListB' List.empty
    static member ToSeq    (WrappedListB' lst)     = List.toSeq lst
    static member FoldBack (WrappedListB' x, f, z) = List.foldBack f x z

type WrappedListC<'s> = WrappedListC of 's list with
    static member (+) (WrappedListC l, WrappedListC x) = WrappedListC (l @ x)
    // TODO v2: FS3559 implicit obj inference
    // static member Zero = WrappedListC List.empty
    static member Sum (lst: seq<WrappedListC<_>>) = Seq.head lst

type WrappedListE<'s> = WrappedListE of 's list with
    static member Return x = WrappedListE [x]
    static member (>>=)  (WrappedListE x: WrappedListE<'T>, f) = WrappedListE (List.collect (f >> (fun (WrappedListE x) -> x)) x)
    static member get_Empty () = WrappedListE List.empty
    static member (<|>) (WrappedListE l, WrappedListE x) = WrappedListE (l @ x)
    
type WrappedListF<'s> = WrappedListF of 's list with
    static member Return x = WrappedListF [x]
    static member (>>=) (WrappedListF x: WrappedListF<'T>, f) = WrappedListF (List.collect (f >> (fun (WrappedListF x) -> x)) x)
    static member Join  (WrappedListF wlst) = SideEffects.add "Join";  WrappedListF wlst >>= id
    static member get_Empty () = WrappedListF List.empty
    static member (<|>) (WrappedListF l, WrappedListF x) = WrappedListF (l @ x)

type WrappedListG<'s> = WrappedListG of 's list with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedListG x) = x in x :> _ seq).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedListG x) = x in x :> _ seq).GetEnumerator () :> Collections.IEnumerator
    static member Return x = WrappedListG [x]
    static member (>>=) (WrappedListG x: WrappedListG<'T>, f) = WrappedListG (List.collect (f >> (fun (WrappedListG x) -> x)) x)
    static member Join  (WrappedListG wlst) = (*SideEffects.add "Join";*)  WrappedListG wlst >>= id
    static member get_Empty () = WrappedListG List.empty
    static member (<|>) (WrappedListG l, WrappedListG x) = WrappedListG (l @ x)
    static member Delay (f: unit -> WrappedListG<_>) = SideEffects.add "Using WrappedListG's Delay"; f ()
    static member Using (resource, body)             = SideEffects.add "Using WrappedListG's Using"; using resource body

type WrappedListH<'s> = WrappedListH of 's list with
    static member Map (WrappedListH lst, f) = WrappedListH (List.map f lst)
    static member inline Sequence (x: WrappedListH<'``Functor<'T>``>) =
        let (WrappedListH lst) = x
        let s = sequence lst : '``Functor<List<'T>>``
        map WrappedListH s : '``Functor<WrappedListH<'T>>``

type WrappedListI<'s> = WrappedListI of 's list with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedListI x) = x in x :> _ seq).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedListI x) = x in x :> _ seq).GetEnumerator () :> Collections.IEnumerator
    static member Return  (x) = SideEffects.add "Using WrappedListI's Return"; WrappedListI [x]
    static member Sum (lst: seq<WrappedListI<_>>) = Seq.head lst


type WrappedSeqA<'s> = WrappedSeqA of 's seq with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedSeqA x) = x in x).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedSeqA x) = x in x).GetEnumerator () :> Collections.IEnumerator
    static member Return x = WrappedSeqA [x]
    static member (>>=) (WrappedSeqA x: WrappedSeqA<'T>, f) = WrappedSeqA (Seq.collect (f >> (fun (WrappedSeqA x) -> x)) x)
    static member Join  (WrappedSeqA wlst) = WrappedSeqA wlst >>= id
    static member get_Empty () = WrappedSeqA List.empty
    static member (<|>) (WrappedSeqA l, WrappedSeqA x) = WrappedSeqA (Seq.append l x)
    static member Delay (f: unit -> WrappedSeqA<_>) =
                    let run (WrappedSeqA s) = s
                    WrappedSeqA (Seq.delay (f >> run))

type WrappedSeqB<'s> = WrappedSeqB of 's seq with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedSeqB x) = x in x).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedSeqB x) = x in x).GetEnumerator () :> Collections.IEnumerator
    static member Return x = WrappedSeqB [x]
    static member (>>=) (WrappedSeqB x: WrappedSeqB<'T>, f) = WrappedSeqB (Seq.collect (f >> (fun (WrappedSeqB x) -> x)) x)
    static member Join  (WrappedSeqB wlst) = WrappedSeqB wlst >>= id
    static member get_Empty () = WrappedSeqB List.empty
    static member (<|>) (WrappedSeqB l, WrappedSeqB x) = WrappedSeqB (Seq.append l x)
    static member Delay (f: unit -> WrappedSeqB<_>) =
                    let run (WrappedSeqB s) = s
                    WrappedSeqB (Seq.delay (f >> run))
    static member TryFinally (computation, compensation) =
                    SideEffects.add "Using WrappedSeqA's TryFinally"
                    try computation finally compensation ()
    static member Using (resource, body) = 
                    SideEffects.add "Using WrappedSeqB's Using"
                    using resource body

type WrappedSeqC<'s> = WrappedSeqC of 's seq with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedSeqC x) = x in x).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedSeqC x) = x in x).GetEnumerator () :> Collections.IEnumerator
    static member Return x = WrappedSeqC [x]
    static member (>>=) (WrappedSeqC x: WrappedSeqC<'T>, f) = WrappedSeqC (Seq.collect (f >> (fun (WrappedSeqC x) -> x)) x)
    static member Join  (WrappedSeqC wlst) = WrappedSeqC wlst >>= id
    static member get_Empty () = WrappedSeqC List.empty
    static member (<|>) (WrappedSeqC l, WrappedSeqC x) = WrappedSeqC (Seq.append l x)
    static member Delay (f: unit -> WrappedSeqC<_>) =
                    let run (WrappedSeqC s) = s
                    WrappedSeqC (Seq.delay (f >> run))
    static member TryFinally (computation, compensation) =
                    SideEffects.add "Using WrappedSeqC's TryFinally"
                    try computation finally compensation ()

type WrappedSeqD<'s> = WrappedSeqD of 's seq with
    static member Return x = SideEffects.add "Using WrappedSeqD's Return"; WrappedSeqD (Seq.singleton x)
    static member (<*>)  (WrappedSeqD f, WrappedSeqD x) = SideEffects.add "Using WrappedSeqD's Apply"; WrappedSeqD (f <*> x)
    static member ToList (WrappedSeqD x) = Seq.toList x
    static member ChooseIndexed (WrappedSeqD x, f) =
            SideEffects.add "Using WrappedSeqD's ChooseIndexed"
            WrappedSeqD (Seq.choosei f x)
    static member Lift3 (f, WrappedSeqD x, WrappedSeqD y, WrappedSeqD z) =
            SideEffects.add "Using WrappedSeqD's Lift3"
            WrappedSeqD (Seq.lift3 f x y z)

type WrappedSeqE<'s> = WrappedSeqE of 's seq with
    static member Reduce (WrappedSeqE x, reduction) = SideEffects.add "Using WrappedSeqE's Reduce"; Seq.reduce reduction x
    static member ToSeq  (WrappedSeqE x) = SideEffects.add "Using WrappedSeqE's ToSeq"; x

type WrappedSeqF<'s> = WrappedSeqF of 's seq with
    interface Collections.Generic.IEnumerable<'s> with member x.GetEnumerator () = (let (WrappedSeqF x) = x in x).GetEnumerator ()
    interface Collections.IEnumerable             with member x.GetEnumerator () = (let (WrappedSeqF x) = x in x).GetEnumerator () :> Collections.IEnumerator    
    static member Return x = SideEffects.add "Using WrappedSeqF's Return"; WrappedSeqF (Seq.singleton x)
    static member (<*>)  (WrappedSeqF f, WrappedSeqF x) = SideEffects.add "Using WrappedSeqF's Apply"; WrappedSeqF (f <*> x)
    static member ToList (WrappedSeqF x) = Seq.toList x

type TestNonEmptyCollection<'a> = private { Singleton: 'a } with
    interface NonEmptySeq<'a> with
        member this.First =
          SideEffects.add "Using TestNonEmptyCollection's Head"
          this.Singleton
        member this.GetEnumerator() =
          SideEffects.add "Using TestNonEmptyCollection's GetEnumerator<>"
          (Seq.singleton this.Singleton).GetEnumerator()
        member this.GetEnumerator() =
          SideEffects.add "Using TestNonEmptyCollection's GetEnumerator"
          (Seq.singleton this.Singleton).GetEnumerator() :> System.Collections.IEnumerator

module TestNonEmptyCollection =
    let Create x = { Singleton = x } :> NonEmptySeq<_>

open System.Collections.Generic
open System.Collections
open System.Threading.Tasks

type ListOnlyIndex<'s> (l: 's list) = 
    interface IList<'s> with 
        member __.Count = List.length l 
        member __.IsReadOnly with get () = true
        member __.Item with get index = List.item index l and set _ _ = failwith "set"
        member __.Add _ = failwith "Add"
        member __.Clear () = failwith "Clear"
        member __.Contains _ = failwith "Contains"
        member __.CopyTo (_, _) = failwith "CopyTo"
        member __.GetEnumerator () : IEnumerator<'s> = failwith "ListOnlyIndex.GetEnumerator"
        member __.GetEnumerator () : IEnumerator = failwith "ListOnlyIndex.GetEnumerator"
        member __.IndexOf _ = failwith "IndexOf"
        member __.Insert (index: int, item:'s) = failwithf "Insert %i %A" index item
        member __.Remove _ = failwith "Remove"
        member __.RemoveAt _ = failwith "RemoveAt"

type ReadOnlyListOnlyIndex<'s> (l: 's list) = 
    interface IReadOnlyList<'s> with 
        member __.Count = List.length l 
        member __.Item with get index = List.item index l
        member __.GetEnumerator () : IEnumerator<'s> = failwith "ReadOnlyListOnlyIndex.GetEnumerator"
        member __.GetEnumerator () : IEnumerator = failwith "ReadOnlyListOnlyIndex.GetEnumerator"

module MonoidTestCompile =
    open System.Collections
    open System.Collections.Generic
    open System.Threading.Tasks

    type MyList<'t> = MyList of list<'t> with
        static member get_Empty () = MyList []
        static member (<|>) (MyList x, MyList y) = MyList (x @ y)

    type MyNum = MyNum of int with
        static member get_Empty () = MyNum 0
        static member FromInt32 x = MyNum x


    // TODO v2
//    let testCompile =
//        let _res1n2 = MyList [1] ++ MyList [2] ++ zero
//        let _res0 : MyNum = zero 

//        let _asQuotation = plus    <@ ResizeArray (["1"]) @> <@ ResizeArray (["2;3"]) @>
//        let _quot123     = plus    <@ ResizeArray ([1])   @> <@ ResizeArray ([2;3])   @>
//        let _quot1       = plus    <@ ResizeArray ([1])   @>      (zero)
//        let _quot23      = plus       (zero)         <@ ResizeArray ([2;3])   @>
//        let _quot13      = plus       (zero)         <@ ("1","3") @>
//        let lzy1 = plus (lazy [1]) (lazy [2;3])
//        let _lzy = plus (zero) lzy1
//        let asy1 = plus (async.Return [1]) (async.Return [2;3])
//        let _asy = plus (zero) asy1
    // TODO v2
(*
        let _bigNestedTuple1 = (1, System.Tuple (8, "ff",3,4,5,6,7,8,9,10,11,12,(),14,15,16,17,18,19,20)) ++ (2, System.Tuple (8, "ff",3,4,5,6,7,8,9,10,11,12,(),14,15,16,17,18,19,20)) ++ (3, System.Tuple (8, "ff",3,4,5,6,7,8,9,10,11,12,(),14,15,16,17,18,19,20))
        let _bigNestedTuple2 = (1, System.Tuple (8, "ff",3,4,5,6,7,8,9,10,11,12,(),14,15,16,17,18,19,20)) ++ (zero, System.Tuple (8, "ff",3,4,5,6,7,8,9,10,11,12,(),14,15,16,17,18,19,20)) ++ zero

        let _nes : NonEmptySeq<_> = plus (NonEmptySeq.singleton 1) (NonEmptySeq.singleton 2)

        let mapA = Map.empty 
                    |> Map.add 1 (async.Return "Hey")
                    |> Map.add 2 (async.Return "Hello")

        let mapB = Map.empty 
                    |> Map.add 3 (async.Return " You")
                    |> Map.add 2 (async.Return " World")

        let mapAB = plus mapA mapB
        let _greeting1 = Async.RunSynchronously mapAB.[2]
        let _greeting2 = Async.RunSynchronously (Seq.sum [mapA; zero; mapB]).[2]

        let dicA = new Dictionary<string,Task<string>> ()
        dicA.["keya"] <- (result "Hey"  : Task<_>)
        dicA.["keyb"] <- (result "Hello": Task<_>)

        let dicB = new Dictionary<string,Task<string>> ()
        dicB.["keyc"] <- (result " You"  : Task<_>)
        dicB.["keyb"] <- (result " World": Task<_>)

        let dicAB = plus dicA dicB
        let _iDicAb   = plus (dicA :> IDictionary<_,_>)         (dicB :> IDictionary<_,_>)
        let _iroDicAb = plus (dicA :> IReadOnlyDictionary<_,_>) (dicB :> IReadOnlyDictionary<_,_>)

        let _greeting3 = extract dicAB.["keyb"]
        let _greeting4 = extract (Seq.sum [dicA; zero; dicB]).["keyb"]

*)
//        let _res2   = Seq.sum [async {return Endo ((+) 2)}; async {return Endo ((*) 10)}; async {return Endo id}; async {return Endo ((%) 3)}; async {return zero} ] |> Async.RunSynchronously |> Endo.run <| 3
        //        let _res330 = Seq.sum [async {return (fun (x:int) -> string x)}; async {return (fun (x:int) -> string (x*10))}; async {return zero } ] </Async.RunSynchronously/>  3
        //        ()








module Functor =
    ()
// TODO v2
(*
    [<Test>]
    let mapDefaultCustom () = 

        SideEffects.reset ()

        // NonEmptyList<_> has Map but at the same time is a seq<_>
        let testVal1 = map ((+) 1) (nelist {10; 20; 30})
        Assert.That (Some testVal1, Is.InstanceOf<Option<NonEmptyList<int>>> ())

        let testVal2 = map ((+) 1) ((ofSeq :seq<_*_> -> Dictionary<_,_>) (seq ["a", 1; "b", 2]))
        Assert.That (Some testVal2, Is.InstanceOf<Option<Dictionary<string,int>>> ())

        let testVal3 = map ((+) 1) (dict (seq ["a", 1; "b", 2]))
        Assert.That (Some testVal3, Is.InstanceOf<Option<IDictionary<string,int>>> ())

        let testVal4 = map ((+) 1) (NonEmptySet.Create(10, 20, 30))
        Assert.That (Some testVal4, Is.InstanceOf<Option<NonEmptySet<int>>> ())

        let testVal5 = map ((+) 1) (NonEmptyMap.Create(("a", 1), ("b", 2)))
        Assert.That (Some testVal5, Is.InstanceOf<Option<NonEmptyMap<string,int>>> ())

        let testVal6 = map ((+) 1) (TestNonEmptyCollection.Create 1)
        Assert.That (Some testVal6, Is.InstanceOf<Option<NonEmptySeq<int>>> ())

        // WrappedSeqD is Applicative. Applicatives are Functors => map should work
        Assert.That (SideEffects.get (), Is.EqualTo (list<string>.Empty))
        let testVal4 = map ((+) 1) (WrappedSeqD [1..3])
        Assert.That (Some testVal4, Is.InstanceOf<Option<WrappedSeqD<int>>> ())
        Assert.That (SideEffects.get (), Is.EqualTo (["Using WrappedSeqD's Return"; "Using WrappedSeqD's Apply"]))
        SideEffects.reset ()
        
        // WrappedListE is a Monad. Monads are Functors => map should work
        let testVal5 = map ((+) 1) (WrappedListE [1..3])
        Assert.That (Some testVal5, Is.InstanceOf<Option<WrappedListE<int>>> ())

        // Same with WrappedListD but WrappedListD is also IEnumerable<_>
        Assert.That (SideEffects.get (), Is.EqualTo (list<string>.Empty))
        let testVal6 = map ((+) 1) (WrappedListD [1..3])
        Assert.That (Some testVal6, Is.InstanceOf<Option<WrappedListD<int>>> ())
        Assert.That (SideEffects.get (), Is.EqualTo (["Using WrappedListD's Bind"; "Using WrappedListD's Return"; "Using WrappedListD's Return"; "Using WrappedListD's Return"]))
        SideEffects.reset ()

        let testVal7 = TestNonEmptyCollection.Create 42
        head testVal7 |> ignore
        Assert.That (SideEffects.get (), Is.EqualTo (["Using TestNonEmptyCollection's Head"]))
        let testVal8 = testVal7 >>= fun i -> result (string i)
        Assert.That (Some testVal8, Is.InstanceOf<Option<NonEmptySeq<string>>> ())
        
        let testVal9 = map ((+) 1) (IReadOnlyCollection.ofList [1..3])
        Assert.That (Some testVal9, Is.InstanceOf<Option<IReadOnlyCollection<int>>> ())

        let testVal10 = map ((+) 1) (async { return 1})
        Assert.That (Some testVal10, Is.InstanceOf<Option<Async<int>>> ())
        areEqual 2 (testVal10 |> Async.RunSynchronously)

    [<Test>]
    let mapSquared () =
        let x =
            [Some 1; Some 2]
            |>>> string
        Assert.That (x, Is.EqualTo ([Some "1"; Some "2"]))
    
    [<Test>]
    let unzip () = 
        let testVal = unzip {Head = (1, 'a'); Tail = [(2, 'b');(3, 'b')]}
        Assert.That (Some testVal, Is.InstanceOf<Option<NonEmptyList<int> * NonEmptyList<char>>> ())

        let testVal2 = unzip (NonEmptyMap.Create((1,(true, 'a')), (2, (false, 'b'))))
        Assert.That (Some testVal2, Is.InstanceOf<Option<NonEmptyMap<int, bool> * NonEmptyMap<int, char>>> ())

    [<Test>]
    let zipTest () =

        SideEffects.reset ()
        let _a = zip (seq [1;2;3]) (seq [1. .. 3. ])
        Assert.That (SideEffects.get (), Is.EqualTo (list<string>.Empty))

        let _b = zip (WrappedListD [1;2;3]) (WrappedListD [1. .. 3. ])
        Assert.That (SideEffects.get (), Is.EqualTo (["Using WrappedListD's zip"]))

        let _c = zip (dict [1,'1' ; 2,'2' ; 4,'4']) (dict [1,'1' ; 2,'2' ; 3,'3'])
        let _d = zip [ 1;2;3 ] [ 1. .. 3. ]
        let _e = zip [|1;2;3|] [|1. .. 3.|]
        let _g = zip ((seq [1;2;3]).GetEnumerator ()) ((seq [1. .. 3. ]).GetEnumerator ())
        let _h = zip (Map.ofSeq [1,'1' ; 2,'2' ; 4,'4']) (Map.ofSeq [1,'1' ; 2,'2' ; 3,'3'])
        let _i = zip (ofSeq [1,'1' ; 2,'2' ; 4,'4'] : Dictionary<_,_>) (ofSeq [1,'1' ; 2,'2' ; 3,'3'] : Dictionary<_,_>)
        let _j = zip (async {return 1}) (async {return '2'})
        let _h = zip (Task.FromResult 1) (Task.FromResult '2')
        let _i = zip List.singleton<int> Array.singleton<int>
        let _k = zip (TestNonEmptyCollection.Create 1) (result 2)

        let _fa a = zip a (seq [1. .. 3. ])
        let _fb a = zip a (WrappedListD [1. .. 3. ])
        let _fc a = zip a (dict [1,'1' ; 2,'2' ; 3,'3'])
        let _fd a = zip a [ 1. .. 3. ]
        let _fe a = zip a [|1. .. 3.|]
        let _fg a = zip a ((seq [1. .. 3. ]).GetEnumerator ())
        let _fh a = zip a (Map.ofSeq [1,'1' ; 2,'2' ; 3,'3'])
        let _fi a = zip a (ofSeq [1,'1' ; 2,'2' ; 3,'3'] : Dictionary<_,_>)
        let _fj a = zip a (async {return '2'})
        let _fh a = zip a (Task.FromResult '2')
        let _fi a = zip a Array.singleton<int>
        let _fj a = zip a (TestNonEmptyCollection.Create 2)

        let _ga b = zip (seq [1;2;3]) b
        let _gb b = zip (WrappedListD [1;2;3]) b
        let _gc b = zip (dict [1,'1' ; 2,'2' ; 4,'4']) b
        let _gd b = zip  [ 1;2;3 ] b
        let _ge b = zip  [|1;2;3|] b
        let _gg b = zip ((seq [1;2;3]).GetEnumerator ()) b
        let _gh b = zip (Map.ofSeq [1,'1' ; 2,'2' ; 4,'4']) b
        let _gi b = zip (ofSeq [1,'1' ; 2,'2' ; 4,'4'] : Dictionary<_,_>) b
        let _gj b = zip (async {return 1}) b
        let _gh b = zip (Task.FromResult 1) b
        let _gh b = zip List.singleton<int> b
        let _gj b = zip (TestNonEmptyCollection.Create 1) b

        let _ha : _ -> _ -> _ seq            = zip
        let _hb : _ -> _ -> _ WrappedListD   = zip
        let _hc : _ -> _ -> IDictionary<_,_> = zip
        let _hd : _ -> _ -> _ list           = zip
        let _he : _ -> _ -> _ []             = zip
        let _hg : _ -> _ -> _ IEnumerator    = zip
        let _hh : _ -> _ -> Map<_,_>         = zip
        let _hi : _ -> _ -> Dictionary<_,_>  = zip
        let _hj : _ -> _ -> Async<_>         = zip
        let _hh : _ -> _ -> Task<_>          = zip
        let _hi : _ -> _ -> (int -> _ )      = zip
        let _hj : _ -> _ -> NonEmptySeq<_>   = zip

        ()
*)

    // TODO v2
    (*
    [<Test>]
    let genericZipShortest () =
        let a = zip [|1; 2; 3|]  [|"a"; "b"|]
        Assert.That (a, Is.EqualTo ([|1,"a"; 2,"b"|]))
        
        let l = zip [1; 2]  ["a"; "b"; "c"]
        Assert.That (l, Is.EqualTo ([1,"a"; 2,"b"]))
        
        let e = zip (ResizeArray [1; 2]) (ResizeArray ["a"; "b"; "c"])
        Assert.That (e, Is.EqualTo (ResizeArray [1,"a"; 2,"b"]))
        
        let nel = zip (NonEmptyList.ofList [1; 2]) (NonEmptyList.ofList ["a"; "b"; "c"])
        Assert.That (nel, Is.EqualTo (NonEmptyList.ofList [1,"a"; 2,"b"]))

    [<Test>]
    let iterTests () =
        let li = [1, 2; 3, 4]
        let di: Dictionary<int, int> = ofList li
        let id = dict li
        let ir = readOnlyDict li
        let ma = Map.ofList li

        let r = ResizeArray<string> []

        iter (r.Add << string) di
        iter (r.Add << string) id
        iter (r.Add << string) ir
        iter (r.Add << string) ma
        Assert.That (r, Is.EqualTo (ResizeArray ["2"; "4"; "2"; "4"; "2"; "4"; "2"; "4"]))
    *)


        
module Foldable =

    // TODO v2
    (*
    let foldables =
        let _10  = foldBack (+) (seq [1;2;3;4]) 0
        let _323 = toList (seq [3;2;3])
        let _03  = filter ((=) 3) (seq [1;2;3])
        ()
    *)

    [<Test>]
    let foldMapDefaultCustom () =
        SideEffects.reset ()
        let x = foldMap ((+) 10) (WrappedListD [1..4]) //= 50 w side effect
        Assert.That (x, Is.EqualTo (50))
        Assert.That (SideEffects.get (), Is.EqualTo (["Using optimized foldMap"]))

        SideEffects.reset ()
        let _ = foldMap ((+) 10) {1..4}  //= 50 w/o side effect
        Assert.That (x, Is.EqualTo (50))
        Assert.That (SideEffects.get (), Is.EqualTo (list<string>.Empty))

    // TODO v2
    (*
    [<Test>]
    let filterDefaultCustom () =
        let wlA1 = WrappedListA [1..10]
        let testVal = filter ((=)2) wlA1
        Assert.That (testVal, Is.EqualTo (WrappedListA [2]))
        Assert.That (Some testVal, Is.InstanceOf<Option<WrappedListA<int>>> ())

        let _twos   = filter ((=) (box 2)) (([1;2;3;4;3;2;1;2;3] |> ofSeq) : Collections.ArrayList)
        let _five   = filter ((=) 5) (WrappedListB' [1;2;3;4;5;6])   // <- Uses the default method for filter.
        let _optionFilter = filter ((=) 3) (Some 4)

        ()

    [<Test>]
    let foldAternatives () = 
        let x = choice [None; Some 3; Some 4; None]
        let y = choice [| []; [3]; [4]; [] |]
        Assert.That (x, Is.EqualTo (Some 3))
        Assert.That (y, Is.EqualTo ([3; 4]))

    [<Test>]
    let fromToSeq () =
        let s = seq [Collections.Generic.KeyValuePair(1, "One"); Collections.Generic.KeyValuePair(2, "Two")]
        let t = {'a'..'d'}

        let dc2:Collections.Generic.Dictionary<_,_> = ofSeq s
        let s' = toSeq dc2

        let arr:_ [] = ofSeq s
        let s'' = toSeq arr

        let str:string = ofSeq t
        let t' = toSeq str 

        Assert.That (toList s', Is.EqualTo (toList s))
        Assert.That (toList s'', Is.EqualTo (toList s))
        Assert.That (toList t', Is.EqualTo (toList t))

        Assert.That (Some s, Is.InstanceOf ((Some s' ).GetType ()))
        Assert.That (Some s, Is.InstanceOf ((Some s'').GetType ()))
        Assert.That (Some t, Is.InstanceOf ((Some t' ).GetType ()))


    [<Test>]
    let sortBy () =
        let l  = [10;4;6;89]
        let l' = sortBy id l
        let s  = WrappedListB [10;4;6;89]
        let s' = sortBy id s
        Assert.That (l', Is.EqualTo ([4;6;10;89]))
        Assert.That (s', Is.EqualTo (WrappedListB [4;6;10;89]))

        let sortedList = sortBy string     [ 11;2;3;9;5;6;7;8;9;10 ]
        let sortedSeq  = sortBy string (seq [11;2;3;9;5;6;7;8;9;10])
        Assert.That (Some sortedList, Is.InstanceOf<Option<list<int>>> ())
        Assert.That (Some sortedSeq, Is.InstanceOf<Option<seq<int>>> ())

    [<Test>]
    let intersperse () =
        Assert.That (intersperse ',' "abcde", Is.EqualTo ("a,b,c,d,e"))
        Assert.That (intersperse "," ["a";"b";"c";"d";"e"], Is.EqualTo (["a";",";"b";",";"c";",";"d";",";"e"]))
    *)

    [<Test>]
    let readOnlyIntercalate () =
        Assert.That (intercalate ", " ["Lorem"; "ipsum"; "dolor"], Is.EqualTo ("Lorem, ipsum, dolor"))
        Assert.That (intercalate ", " (ReadOnlyCollection( [|"Lorem"; "ipsum"; "dolor"|] )), Is.EqualTo ("Lorem, ipsum, dolor"))


    [<Test>]
    let readOnlyTryPick () =
        let readOnlyCollection = ReadOnlyCollection( [|1..10|] )
        let iReadOnlyList = readOnlyCollection :> IReadOnlyList<_>        
        let picker i = if i % 3 = 0 then Some i else None
        Assert.That (tryPick picker [1..10], Is.EqualTo (Some 3))
        Assert.That (tryPick picker readOnlyCollection, Is.EqualTo (Some 3))
        Assert.That (tryPick picker iReadOnlyList, Is.EqualTo (Some 3))

    [<Test>]
    let readOnlyTryFind () =
        let predicate i = i % 3 = 0
        let readOnlyCollection = ReadOnlyCollection( [|1..10|] )
        let iReadOnlyList = readOnlyCollection :> IReadOnlyList<_>
        Assert.That (tryFind predicate [1..10], Is.EqualTo (Some 3))
        Assert.That (tryFind predicate readOnlyCollection, Is.EqualTo (Some 3))
        Assert.That (tryFind predicate iReadOnlyList, Is.EqualTo (Some 3))

    [<Test>]
    let readOnlyfoldMap () =
        let readOnlyCollection = ReadOnlyCollection( [|1..4|] )
        let iReadOnlyList = readOnlyCollection :> IReadOnlyList<_>
        Assert.That (foldMap ((+) 10) readOnlyCollection, Is.EqualTo (50))
        Assert.That (foldMap ((+) 10) iReadOnlyList, Is.EqualTo (50))

    [<Test>]
    let exists () =
        SideEffects.reset ()
        let _ = exists ((=) 2) [1..3]
        let _ = exists ((=) '2') (System.Text.StringBuilder "abc")
        let _ = exists ((=) 2) (NonEmptySet.Create(1,2,3))
        let _ = exists ((=) 2) (WrappedListA [1..3])
        let _ = exists ((=) 2) (WrappedListD [1..3])
        areEqual ["Using WrappedListA's Exists"; "Using WrappedListD's Exists"] (SideEffects.get ())
        ()

    [<Test>]
    let pick () =
        SideEffects.reset ()
        let _ = pick Some [1..3]
        let _ = pick Some (System.Text.StringBuilder "abc")
        let _ = pick Some (NonEmptySet.Create(1,2,3))
        let _ = pick Some (WrappedListA [1..3])
        let _ = pick Some (WrappedListD [1..3])
        areEqual ["Using WrappedListA's Pick"; "Using WrappedListD's Pick"] (SideEffects.get ())
        ()

    [<Test>]
    let minimum () =
        SideEffects.reset ()
        let _ = minimum [1..3]
        let _ = minimum (System.Text.StringBuilder "abc")
        let _ = minimum (NonEmptySet.Create(1,2,3))
        let _ = minimum (WrappedListA [1..3])
        let _ = minimum (WrappedListD [1..3])
        areEqual ["Using WrappedListA's Min"; "Using WrappedListD's Min"] (SideEffects.get ())
        ()

    [<Test>]
    let maxBy () =
        SideEffects.reset ()
        let _ = maxBy id [1..3]
        let _ = maxBy id (System.Text.StringBuilder "abc")
        let _ = maxBy id (NonEmptySet.Create(1,2,3))
        let _ = maxBy id (WrappedListA [1..3])
        let _ = maxBy id (WrappedListD [1..3])
        areEqual ["Using WrappedListA's MaxBy"; "Using WrappedListD's MaxBy"] (SideEffects.get ())
        ()

    [<Test>]
    let length () =
        SideEffects.reset ()
        let _ = length [1..3]
        let _ = length (System.Text.StringBuilder "abc")
        let _ = length (NonEmptySet.Create(1,2,3))
        let _ = length (WrappedListA [1..3])
        let _ = length (WrappedListD [1..3])
        areEqual ["Using WrappedListA's Length"; "Using WrappedListD's Length"] (SideEffects.get ())
        ()

    [<Test>]
    let tryHead () =
        let s                = tryHead <| seq [1;2]
        let s': int option   = tryHead <| seq []
        areEqual s (Some 1)
        areEqual s' None

        let l                = tryHead [1;2;3]
        let l': int option   = tryHead []
        areEqual l (Some 1)
        areEqual l' None

        let a                = tryHead [|1|]
        let a': int option   = tryHead [||]
        areEqual a (Some 1)
        areEqual a' None

        let nes              = tryHead <| NonEmptySeq.ofList [1;2]
        areEqual nes (Some 1)

        let str                = tryHead "string"
        let str': char option  = tryHead ""
        areEqual str (Some 's')
        areEqual str' None

        let sb               = tryHead (System.Text.StringBuilder("string"))
        let sb'              = tryHead (System.Text.StringBuilder())
        areEqual sb (Some 's')
        areEqual sb' None
        ()

    [<Test>]
    let tryLast () =
        let s                = tryLast <| seq [1;2]
        let s': int option   = tryLast <| seq []
        areEqual s (Some 2)
        areEqual s' None

        let l                = tryLast [1;2;3]
        let l': int option   = tryLast []
        areEqual l (Some 3)
        areEqual l' None

        let a                = tryLast [|1|]
        let a': int option   = tryLast [||]
        areEqual a (Some 1)
        areEqual a' None

        let nes              = tryLast <| NonEmptySeq.ofList [1;2]
        areEqual nes (Some 2)

        let str                = tryLast "string"
        let str': char option  = tryLast ""
        areEqual str (Some 'g')
        areEqual str' None

        let sb               = tryLast (System.Text.StringBuilder("string"))
        let sb'              = tryLast (System.Text.StringBuilder())
        areEqual sb (Some 'g')
        areEqual sb' None
        ()


    [<Test>]
    let testCompileAndExecuteTryItem () =

        let a = Map.ofSeq [1, "one"; 2, "two"]
        let _ = tryItem 1 a

        let b = dict [1, "one"; 2, "two"]
        let _ = tryItem 1 b

        let c = "two"
        let _ = tryItem 1 c

        let d = System.Text.StringBuilder "one"
        let _ = tryItem 1 d

        let e = array2D [[1;2];[3;4];[5;6]]
        let _ = tryItem (1, 1) e

        let f = [1, "one"; 2, "two"]
        let _ = tryItem 1 f

        let g = [|1, "one"; 2, "two"|]
        let _ = tryItem 1 g

        let h = ResizeArray [1, "one"; 2, "two"]
        let _ = tryItem 1 h

        let i = Array3D.create 3 2 2 0
        let _ = tryItem (1, 1, 1) i

        let j = Array4D.create 3 2 2 3 0
        let _ = tryItem (1, 1, 1, 1) j

        let k = NonEmptyMap.Create (("a", 1), ("b", 2))
        let _ = tryItem "b" k

        let w = WrappedListA [1, "one"; 2, "two"]
        let _ = tryItem 1 w

        ()

    // TODO v2: traversei result is not an option instance
    // [<Test>]
    // let testCompileAndExecuteTraverseIndexed () =
    //     let nem = NonEmptyMap.Create (("a", Some 1), ("b", Some 2), ("c", Some 3))
    //     let rs1 = traversei (fun _ v -> v) nem
    //     Assert.That (rs1, Is.InstanceOf<option<NonEmptyMap<string, int>>> ())

    [<Test>]
    let tryItemReadonly () =
        let d = ReadOnlyDictionary (dict [1, "one"; 2, "two"])
        let iReadOnlyDict = d :> IReadOnlyDictionary<_,_>
        let l = ReadOnlyCollection [|1..10|]
        let iReadOnlyList = l :> IReadOnlyList<_>
        let rarr = ResizeArray [|1..10|]
        Assert.That (tryItem 1 d, Is.EqualTo (Some "one"))
        Assert.That (tryItem 1 iReadOnlyDict, Is.EqualTo (Some "one"))
        Assert.That (item 1 d, Is.EqualTo ("one"))
        Assert.That (item 1 iReadOnlyDict, Is.EqualTo ("one"))
        Assert.That (item 1 l, Is.EqualTo (2))
        Assert.That (item 1 rarr, Is.EqualTo (2))
        Assert.That (item 1 iReadOnlyList, Is.EqualTo (2))
        Assert.That (tryItem 1 l, Is.EqualTo (Some 2))
        Assert.That (tryItem 1 iReadOnlyList, Is.EqualTo (Some 2))
        Assert.That (tryItem 1 rarr, Is.EqualTo (Some 2))

    [<Test>]
    let mapiUsage () =
        let m = Map.ofList [1, "one"; 2, "two"]
        let l = ReadOnlyCollection [|1..2|]
        let iReadOnlyList = l :> IReadOnlyList<_>
        let rarr = ResizeArray [|1..2|]
        let mapDS = sprintf "%d-%s"
        areEquivalent [KeyValuePair(1,"1-one"); KeyValuePair(2,"2-two")] (mapi mapDS m)
        let mapDD = sprintf "%d-%d"
        areEquivalent ["0-1";"1-2"] (mapi mapDD l)
        areEquivalent ["0-1";"1-2"] (mapi mapDD iReadOnlyList)
        areEquivalent ["0-1";"1-2"] (mapi mapDD rarr)

        // correct overload:
        SideEffects.reset ()
        areEquivalent ["0-1";"1-2"] (mapi mapDD (WrappedListD [1..2]))
        areEqual ["Using WrappedListD's MapIndexed"] (SideEffects.get ())
        SideEffects.reset ()
        areEquivalent ["0-1";"1-2"] (MapIndexed.InvokeOnInstance mapDD (WrappedListD [1..2]))
        areEqual ["Using WrappedListD's MapIndexed"] (SideEffects.get ())

    [<Test>]
    let iteriUsage () =
        let m = Map.ofList [1, "one"; 2, "two"]
        SideEffects.reset ()
        iteri (fun i v -> SideEffects.add <| sprintf "Got %d-%s" i v) m
        areEquivalent ["Got 1-one";"Got 2-two"] (SideEffects.get ())

        SideEffects.reset ()
        let onIteration i v= ()
        iteri onIteration (WrappedListD [1..2])
        areEqual ["Using WrappedListD's IterateIndexed"] (SideEffects.get ())
        SideEffects.reset ()
        IterateIndexed.InvokeOnInstance onIteration (WrappedListD [1..2])
        areEqual ["Using WrappedListD's IterateIndexed"] (SideEffects.get ())

    [<Test>]
    let foldiUsage () =
        SideEffects.reset ()
        let folder (s:int) (i:int) (t:int) = t * s - i
        let wlist = WrappedListD [1..2]
        let res = foldi folder 10 wlist
        areEquivalent ["Using WrappedListD's FoldIndexed"] (SideEffects.get ())
        areEqual 19 res
        SideEffects.reset ()
        let res1 = FoldIndexed.InvokeOnInstance folder 10 wlist
        areEquivalent ["Using WrappedListD's FoldIndexed"] (SideEffects.get ())
        areEqual 19 res1

    // TODO v2
    (*
    [<Test>]
    let traverseiUsage () =
        let m1 = WrappedMapA.ofList [(1, [1;1;1]); (2, [2;2;2])]

        SideEffects.reset ()
        let r1 = m1 |> TraverseIndexed.InvokeOnInstance (fun _ _ -> None)
        Assert.That (r1, Is.EqualTo (None))
        areEquivalent ["Using WrappedMapA's TraverseIndexed"] (SideEffects.get ())

        SideEffects.reset ()
        let r1 = m1 |> traversei (fun _ _ -> None)
        Assert.That (r1, Is.EqualTo (None))
        areEquivalent ["Using WrappedMapA's TraverseIndexed"] (SideEffects.get ())

        SideEffects.reset ()
        let r2 = m1 |> TraverseIndexed.InvokeOnInstance (fun i v -> if List.forall ((=) i) v then Some (i :: v) else None)
        areEqual (WrappedMapA.ofList [(1, [1;1;1;1]); (2, [2;2;2;2])]) r2.Value
        areEquivalent ["Using WrappedMapA's TraverseIndexed"] (SideEffects.get ())

        SideEffects.reset ()
        let r3 = m1 |> traversei (fun i v -> if List.forall ((=) i) v then Some (i :: v) else None)
        areEqual (WrappedMapA.ofList [(1, [1;1;1;1]); (2, [2;2;2;2])]) r3.Value
        areEquivalent ["Using WrappedMapA's TraverseIndexed"] (SideEffects.get ())

    *)
    [<Test>]
    let findIndexUsage () =
        let m1 = WrappedListD [0..4]
        SideEffects.reset ()
        let i1 = findIndex ((=) 2) m1
        areEquivalent ["Using WrappedListD's FindIndex"] (SideEffects.get ())
        areEqual i1 2

    [<Test>]
    let findSliceIndexUsage () =
        let m1 = WrappedListD [0..4]
        let m2 = WrappedListD [1..3]
        SideEffects.reset ()
        let i1 = findSliceIndex m2 m1
        areEquivalent ["Using WrappedListD's FindSliceIndex"] (SideEffects.get ())
        areEqual i1 1

    [<Test>]
    let findLastSliceIndexUsage () =
        let m1 = WrappedListD [0..4]
        let m2 = WrappedListD [1..3]
        SideEffects.reset ()
        let i1 = findLastSliceIndex m2 m1
        areEquivalent ["Using WrappedListD's FindLastSliceIndex"] (SideEffects.get ())
        areEqual i1 1

module Monad = 
    // TODO v2
    (*
    [<Test>]
    let joinDefaultCustom () =
        let x = join [[1];[2]]
        Assert.That (x, Is.EqualTo ([1;2]))
        let y: WrappedListE<_> = join (WrappedListE [WrappedListE [1];WrappedListE [2]])
        Assert.That (y, Is.EqualTo (WrappedListE [1;2]))
        SideEffects.reset ()
        let z = join (WrappedListF [WrappedListF [1];WrappedListF [2]])
        Assert.That (z, Is.EqualTo (WrappedListF [1;2]))
        Assert.That (SideEffects.get (), Is.EqualTo (["Join"]))

    *)
    [<Test>]
    let workFlow () =
        let testVal = 
            monad {
                let! x1 = WrappedListD [1;2]
                let! x2 = WrappedListD [10;20]
                return ((+) x1 x2) }
        Assert.That (testVal, Is.InstanceOf<WrappedListD<int>> ())

    // TODO v2: DelayForCont overflows the stack and crashes the test host
    (*
    [<Test>]
    let DelayForCont () = 
        // If Delay is not properly implemented this will stack-overflow
        // See http://stackoverflow.com/questions/11188779/stackoverflow-in-continuation-monad
#if MONO
        Assert.Ignore ()
#else
        let map f xs =
            let rec loop xs =
                monad {
                    match xs with
                    | [] -> return []
                    | x :: xs ->
                        let! xs = loop xs
                        return f x :: xs }
            Cont.run (loop xs) id
        let _ = [1..100000] |> map ((+) 1)
        Assert.Pass ()
#endif
    *)





type ZipList<'s> = ZipList of 's seq with
    static member Map    (ZipList x, f:'a->'b)               = ZipList (Seq.map f x)
    static member Return (x:'a)                              = ZipList (Seq.initInfinite (konst x))
    static member (<*>) (ZipList (f:seq<'a->'b>), ZipList x) = ZipList (Seq.zip f x |> Seq.map (fun (f, x) -> f x)) : ZipList<'b>
    
type ZipList'<'s> = ZipList' of 's seq with
    static member Return (x:'a)                                = ZipList' (Seq.initInfinite (konst x))
    static member (<*>) (ZipList' (f:seq<'a->'b>), ZipList' x) = ZipList' (Seq.zip f x |> Seq.map (fun (f, x) -> f x)) : ZipList'<'b>

module Applicative = 
    // TODO v2
    (*
    [<Test>]
    let applicativeMath () =
        let inline (+) (a: 'T) (b: 'T) : 'T = a + b
        let inline ( .+  ) (x: 'Functor't)     (y: 't)             = map ((+)/> y) x : 'Functor't
        let inline (  +. ) (x: 't)             (y: 'Functor't)     = map ((+)   x) y : 'Functor't
        let inline ( .+. ) (x: 'Applicative't) (y: 'Applicative't) = (+) <!> x <*> y : 'Applicative't

        let testVal = [1;2] .+. [10;20] .+. [100;200] .+  2
        Assert.That (testVal, Is.EqualTo ([113; 213; 123; 223; 114; 214; 124; 224]))
        Assert.That (Some testVal, Is.InstanceOf<Option<list<int>>> ())

        let testVal2 = NonEmptySeq.create 1 [2] .+. NonEmptySeq.create 10 [20] .+. NonEmptySeq.create 100 [200] .+ 2
        Assert.That (Seq.toList testVal2, Is.EqualTo ([113; 213; 123; 223; 114; 214; 124; 224]))
        Assert.That (Some testVal2, Is.InstanceOf<Option<NonEmptySeq<int>>> ())

        let testLTE1 = Some 1 .<=. Some 2
        Assert.That (testLTE1, Is.EqualTo (Some true))
        Assert.That (testLTE1, Is.InstanceOf<Option<bool>> ())

        let testLTE2 = Some 1 .<= 2
        Assert.That (testLTE2, Is.EqualTo (Some true))
        Assert.That (testLTE2, Is.InstanceOf<Option<bool>> ())
        
        let testLTE3 = 3 <=. Some 1
        Assert.That (testLTE3, Is.EqualTo (Some false))
        Assert.That (testLTE3, Is.InstanceOf<Option<bool>> ())

        let testLTE4 = Some 3 .<=. Some 3
        Assert.That (testLTE4, Is.EqualTo (Some true))
        Assert.That (testLTE4, Is.InstanceOf<Option<bool>> ())

        let testGTE1 = Some 1 .>=. Some 2
        Assert.That (testGTE1, Is.EqualTo (Some false))
        Assert.That (testGTE1, Is.InstanceOf<Option<bool>> ())

        let testGTE2 = Some 1 .>= 2
        Assert.That (testGTE2, Is.EqualTo (Some false))
        Assert.That (testGTE2, Is.InstanceOf<Option<bool>> ())
        
        let testGTE3 = 3 >=. Some 1
        Assert.That (testGTE3, Is.EqualTo (Some true))
        Assert.That (testGTE3, Is.InstanceOf<Option<bool>> ())

        let testGTE4 = Some 3 .>=. Some 3
        Assert.That (testGTE4, Is.EqualTo (Some true))
        Assert.That (testGTE4, Is.InstanceOf<Option<bool>> ())

    *)
    [<Test>]
    let applicatives () =

        let run (ZipList x) = x
        let run' (ZipList' x) = x


        // Test Applicative (functions)
        let fn = 
            let mutable x = 0
            fun () -> 
                x <- x + 1
                x
        let res607 = map (+) ( (*) 100 ) 6 7
        let res606 = ( (+) <*>  (*) 100 ) 6
        let res508 = (map (+) ((+) 3 ) <*> (*) 100) 5
        let res123 = (map tuple3 fn <*> fn <*> fn) ()
        let res456 = (sequence [fn; fn; fn] : unit -> int list) ()

        // Test Applicative (ZipList)
        let res9n5  = map ((+) 1) (ZipList [8;4])
        let _20n30  = result (+) <*> result 10 <*> ZipList [10;20]
        let _18n14  = result (+) <*> ZipList [8;4] <*> result 10
        let res9n5' = map ((+) 1) (ZipList' [8;4])

        Assert.That (res607, Is.EqualTo (607))
        Assert.That (res606, Is.EqualTo (606))
        Assert.That (res508, Is.EqualTo (508))
        Assert.That (res123, Is.EqualTo ((1,2,3)))
        Assert.That (res456, Is.EqualTo ([4;5;6]))
        Assert.That (toList (run' res9n5'), Is.EqualTo (toList (run res9n5)))

        // WrappedSeqC is Monad. Monads are Applicatives => (<*>) should work
        let (res3: WrappedSeqC<_>) = WrappedSeqC [(+) 1] <*> WrappedSeqC [2]
        Assert.That (res3, Is.EqualTo (WrappedSeqC [3]))

        // Check user defined types implementing IEnumerable don't default to seq<_>
        let res4 = WrappedSeqF [(+) 1] <*> WrappedSeqF [3]
        Assert.That (Some res4, Is.InstanceOf<Option<WrappedSeqF<int>>> ())
        Assert.That (res4, Is.EqualTo (WrappedSeqF [4]))
        let res5 = WrappedSeqF [(+)] <*> WrappedSeqF [3] <*> WrappedSeqF [2]
        Assert.That (Some res5, Is.InstanceOf<Option<WrappedSeqF<int>>> ())
        Assert.That (res5, Is.EqualTo (WrappedSeqF [5]))

        let testVal11 = (+) "h" <!> dict [1, "i"; 2, "ello"]
        Assert.That (testVal11, Is.EqualTo (dict [(1, "hi"); (2, "hello")]))

    // TODO v2
    (*
    [<Test>]
    let testLift2 () =
        let expectedEffects = ["Using WrappedSeqD's Return"; "Using WrappedSeqD's Apply"; "Using WrappedSeqD's Apply"]
        SideEffects.reset ()
        let _ = (WrappedSeqD [1] , WrappedSeqD [2]) ||> lift2 (+)
        Assert.That (SideEffects.get (), Is.EqualTo (expectedEffects))

        let a1 = StateT <| fun x -> (async { return 1, "Here's the state " +  x})
        let b1 = StateT <| fun x -> (async { return 5, "Here's the other state " +  x})
        let r1 = lift2 (+) a1 b1
        Assert.That ((StateT.run r1 "S" |> Async.RunSynchronously), Is.EqualTo ((6, "Here's the other state Here's the state S")))

        let a2 = WriterT <| (async { return 1, "Here's the state "})
        let b2 = WriterT <| (async { return 5, "Here's the other state "})
        let r2 = lift2 (+) a2 b2
        Assert.That ((WriterT.run r2 |> Async.RunSynchronously), Is.EqualTo ((6, "Here's the state Here's the other state ")))

        let a3 = ReaderT <| fun x -> (async { return "Here's the state " +  x})
        let b3 = ReaderT <| fun x -> (async { return "Here's the other state " +  x})
        let r3 = lift2 (+) a3 b3
        Assert.That ((ReaderT.run r3 "S" |> Async.RunSynchronously), Is.EqualTo ("Here's the state SHere's the other state S"))

*)
// Idiom brackets from http://www.haskell.org/haskellwiki/Idiom_brackets
type Ii = Ii
type Ji = Ji
type J = J
type Idiomatic = Idiomatic with
    static member inline ($) (Idiomatic, si) = fun sfi x -> (Idiomatic $ x) (sfi <*> si)
    static member        ($) (Idiomatic, Ii) = id

// TODO v2: module IdiomBrackets commented out, dynamic invocation of op_Dollar is not supported at runtime
(*
module IdiomBrackets =
    [<Test>]
    let idiomBrackets () =
        let inline idiomatic a b = (Idiomatic $ b) a
        let inline iI x = (idiomatic << result) x

        let res3n4''  = iI ((+) 2) [1;2] Ii
        let res3n4''' = iI (+) (result 2) [1;2] Ii   // fails to compile when constraints are not properly defined
        Assert.That (res3n4'', Is.EqualTo ([3;4]))
        Assert.That (res3n4''', Is.EqualTo ([3;4]))
*)

module Alternative =
    
    // TODO v2
    (*
    let testEmpty () =
        let _: WrappedListE<int> = empty
        let _: list<int>         = empty
        let _: WrappedListG<int> = empty
        let _: seq<int>          = empty
        
        // shoud not compile. 
        // Although WrappedListD implements IEnumerable, it should explicitely implement Empty. Not all IEnumerables have empty.
        // let (z: WrappedListD<int>) = empty
        ()

    let testAppend () =
        let _ = WrappedListE [1;2] <|> WrappedListE [3;4]
        let _ = [1;2] <|> [3;4]
        let _ = WrappedListG [1;2] <|> WrappedListG [3;4]
        let _ = seq [1;2] <|> seq [3;4]
        let _ = NonEmptySeq.create 1 [2] <|> NonEmptySeq.create 3 [4]

        // shoud not compile. 
        // Although WrappedListD implements IEnumerable, it should explicitely implement (<|>). Not all IEnumerables have (<|>).
        // let z = WrappedListD [1;2] ++ WrappedListD [3;4]
        ()

    *)
    ()
    // TODO v2
    (*
    [<Test>]
    let testEmptyAndAppendForCustomType () =
        let u = WrappedListE [1;2]
        let v = WrappedListG [1;2]
        let w = u <|> empty
        let x = empty <|> u
        let y = v <|> empty
        let z = empty <|> v
        Assert.That (w, Is.EqualTo (u))
        Assert.That (x, Is.EqualTo (u))
        Assert.That (y, Is.EqualTo (v))
        Assert.That (z, Is.EqualTo (v))

    [<Test>]
    let testOptionTAppliesFunctionOnce () =
        SideEffects.reset ()
        let x = OptionT <| async { SideEffects.add "hello"; return Some 1 }
        let y = OptionT <| async { SideEffects.add "good bye"; return Some 2 }

        let z = (x <|> y) |> OptionT.run |> Async.RunSynchronously

        Assert.That (SideEffects.get (), Is.EqualTo (["hello"]))
        Assert.That (z, Is.EqualTo (Some 1))

    [<Test>]
    let testChoice () =
        let s = seq { 
            yield (SideEffects.add "a"; None)
            yield (SideEffects.add "b"; None)
            yield (SideEffects.add "c"; Some 'c')
            yield (SideEffects.add "d"; Some 'd')
            yield (SideEffects.add "e"; None)
            yield (SideEffects.add "f"; Some 'f')
            }

        let t = seq { 
            yield (SideEffects.add "a"; Error "a")
            yield (SideEffects.add "b"; Error "b")
            yield (SideEffects.add "c"; Ok 'c')
            yield (SideEffects.add "d"; Ok 'd')
            yield (SideEffects.add "e"; Error "e")
            yield (SideEffects.add "f"; Ok 'f')
            }


        let v = seq { 
            yield (SideEffects.add "a"; Failure ["a"])
            yield (SideEffects.add "b"; Failure ["b"])
            yield (SideEffects.add "c"; Success 'c')
            yield (SideEffects.add "d"; Success 'd')
            yield (SideEffects.add "e"; Failure ["e"])
            yield (SideEffects.add "f"; Success 'f')
            }

        let shortList, fullList = ["a"; "b"; "c"; "d"], ["a"; "b"; "c"; "d"; "e"; "f"]

        SideEffects.reset ()
        let _ = choice s                               // uses specific overload for seqs
        Assert.That (SideEffects.get (), Is.EqualTo (shortList)) // short-circuits

        SideEffects.reset ()
        let _ = choice (toList s)                     // uses specific overload for lists
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to list forces all side-effects

        SideEffects.reset ()
        let _ = choice (toArray s)                    // uses specific overload for arrays
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to array forces all side-effects

        SideEffects.reset ()
        let _ = choice (NonEmptyList.ofList (toList s)) // uses Default1 (Choice defined on NonEmptyList)
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to list forces all side-effects

        SideEffects.reset ()
        let _ = choice (ofSeq s: Set<_>)              // use Default3: choice of an alternative
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to set forces all side-effects

        SideEffects.reset ()
        let _ = choice (NonEmptyList.ofList (toList t)) // uses Default1 (Choice defined on NonEmptyList)
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to set forces all side-effects

        SideEffects.reset ()
        let _ = choice (WrappedSeqE t)                // uses Default2
        Assert.That (SideEffects.get (), Is.EqualTo ("Using WrappedSeqE's ToSeq"::shortList)) // short-circuits

        SideEffects.reset ()
        let _ = choice (toList v)                    // uses specific overload for lists
        Assert.That (SideEffects.get (), Is.EqualTo (fullList)) // short-circuits but the conversion to set forces all side-effects


    *)


module MonadTransformers =
    // TODO v2
    (*
    [<Test>]
    let testCompileResultT () =
        // Test MonadError
        let _err1Layers = catch (Error "Invalid Value") (fun s -> Error ["the error was: " + s]) : Result<int, _>


        let someResultFunction foo = if foo = "foo" then Result.Ok foo else Result.Error "not good"

        let doSomeOperation x = ResultT <| async {
            if x < 10 then return Result.Ok 10
            else return Result.Error "failure" }

        let okFoo10Comp: ResultT<_> =
            monad {
                let! resFoo = ResultT.hoist <| someResultFunction "foo"
                let! res10  = doSomeOperation 0
                return (resFoo, res10) } 
            </catch/> (fun s -> throw ("The error was: " + s))

        let _okFoo10 = okFoo10Comp |> ResultT.run |> Async.RunSynchronously

        ()

    [<Test>]
    let testCompileChoiceT () =
        // Test MonadError
        let _err1Layers = catch (Choice2Of2 "Invalid Value") (fun s -> Choice2Of2 ["the error was: " + s]) : Choice<int, _>


        let someErrorFunction foo = if foo = "foo" then Choice1Of2 foo else Choice2Of2 "not good"

        let doSomeOperation x = ChoiceT <| async {
            if x < 10 then return Choice1Of2 10
            else return Choice2Of2 "failure"   }

        let okFoo10Comp: ChoiceT<_> =
            monad {
                let! resFoo = ChoiceT.hoist <| someErrorFunction "foo"
                let! res10  = doSomeOperation 0
                return (resFoo, res10) }
            </catch/> (fun s -> throw ("The error was: " + s))

        let _okFoo10 = okFoo10Comp |> ChoiceT.run |> Async.RunSynchronously

        // test generic put (no unknown(1,1): error FS0073: internal error: Undefined or unsolved type variable:  ^_?51242)
        let initialState = -1
        let _ = put initialState : ListT<State<int, unit list>>
        let _ = put initialState : ChoiceT<State<int, Choice<unit,string>>>

        ()

    [<Test>]
    let testStateT () =
        let lst1: StateT<string,_> = StateT.lift [1;2]
        let lst2: StateT<string,_> = StateT.lift [4;5]

        let m = monad { 
            let! x =  lst1
            let! y =  lst2
            do! modify String.toUpper
            let! st = gets String.length
            return (x, y +  st)
            }

        Assert.That (StateT.run m "ok", Is.EqualTo ([((1, 6), "OK"); ((1, 7), "OK"); ((2, 6), "OK"); ((2, 7), "OK")]))

        ()

    type RErrors = | NegativeValue
    [<Test>]
    let testCompilationMT1 () =

        let fn : ResultT<Reader<int,Result<_,RErrors>>> = 
            monad {
               let! x1 = lift ask
               let! x2 = 
                   if x1 > 0 then result 1
                   else ResultT (result (Error NegativeValue)) 
               return x1 + x2
            }

        let x = (fn |> ResultT.run |> Reader.run) 10
        areEqual (Ok 11) x
        let y = (fn |> ResultT.run |> Reader.run) -1
        areEqual (Error NegativeValue) y
    *)
    ()

module ProfunctorDefaults =
    // TODO v2
    (*
    type Fun<'T,'U> = Fun of ('T -> 'U) with
        static member Dimap ((Fun f): Fun<'B,'C>, g: 'A->'B, h:'C->'D) = Fun (g >> f >> h)

    let a = lmap id (Fun int)
    let b = rmap id (Fun float)
    let b' = map id (Fun float)
    *)
    ()

module BifunctorDefaults =
    // TODO v2
    (*
    type Tup<'a,'b> = Tup of ('a * 'b) with
        static member Bimap (Tup (a, b), f, g) = Tup (f a, g b)

    let a = first  string (Tup (1, '2'))
    let b = second string (Tup (1, '2'))
    let b' =  map  string (Tup (1, '2'))
    *)
    ()

module Invariant =
    // TODO v2
    (*
    type StringCodec<'t> = StringCodec of ReaderT<string, Result<'t,string>> * ('t -> Const<string, unit>) with
        static member Invmap (StringCodec (d, e), f: 'T -> 'U, g: 'U -> 'T) = StringCodec (map f d, contramap g e)
    module StringCodec =
        let decode (StringCodec (d,_)) x = ReaderT.run d x
        let encode (StringCodec (_,e)) x = Const.run (e x)

    [<Test>]
    let testStringToIntDerivedFromFloat() =
        let floatCodec = StringCodec (ReaderT (tryParse >> Option.toResultWith "Parse error"), string<float> >> Const)
        let floatParsed  = StringCodec.decode floatCodec "1.8"
        let floatEncoded = StringCodec.encode floatCodec 1.5
        Assert.That (floatParsed, Is.EqualTo (Result<float, string>.Ok 1.8))
        Assert.That (floatEncoded, Is.EqualTo ("1.5"))

        let intCodec = invmap int<float> float<int> floatCodec
        let oneParsed  = StringCodec.decode intCodec "1"
        let tenEncoded = StringCodec.encode intCodec 10
        Assert.That (oneParsed, Is.EqualTo (Result<int, string>.Ok 1))
        Assert.That (tenEncoded, Is.EqualTo ("10"))
    *)
    ()

module Categories =
    // TODO v2
    (*
    // Kleisli (slightly different definition)

    open FSharpPlus.Control

    type Kleisli<'t, '``monad<'u>``> = Kleisli of ('t -> '``monad<'u>``) with

        // Profunctor
        static member inline Dimap (Kleisli bmc :Kleisli<'B,'``Monad<'C>``>, ab:'A->'B, cd:'C->'D) = let cmd = map cd in Kleisli (ab >> bmc >> cmd) : Kleisli<'A,'``Monad<'D>``>
        static member        Contramap (Kleisli f    :Kleisli<'B,'``Monad<'C>``>, k:'A->'B            ) = Kleisli (k >> f)       : Kleisli<'A,'``Monad<'C>``>
        static member inline Map (Kleisli f    :Kleisli<'B,'``Monad<'C>``>, cd:'C->'D           ) = Kleisli (map cd << f) : Kleisli<'B,'``Monad<'D>``>
    
        // Category
        static member inline get_Id () = Kleisli result :Kleisli<'a,'b>
        static member inline (<<<) (Kleisli f, Kleisli g) = Kleisli (g >=> f)

        // Arrow
        static member inline Arr f = Kleisli ((<<) result f)
        static member inline First  (Kleisli f) = Kleisli (fun (b, d) -> f b >>= fun c -> result (c, d))
        static member inline Second (Kleisli f) = Kleisli (fun (d, b) -> f b >>= fun c -> result (d, c))
        static member inline (|||) (Kleisli f, Kleisli g) = Kleisli (FSharpPlus.Choice.either g f)

        static member inline (+++) (Kleisli (f:'T->'u), Kleisli (g:'v->'w)) =
            Fanin.InvokeOnInstance (Kleisli (f >=> ((<<) result Choice2Of2))) (Kleisli (g >=> ((<<) result Choice1Of2))) : Kleisli<Choice<'v,'T>,'z>

        static member inline Left (Kleisli f) =
            let inline (+++) a b = AcMerge.Invoke a b
            AcMerge.Invoke (Kleisli f) (Arr.Invoke (Id.Invoke ()))
        static member inline Right (Kleisli f) =
            let inline (+++) a b = AcMerge.Invoke a b
            (+++) (Arr.Invoke (Id.Invoke ())) (Kleisli f)
        static member get_App () = Kleisli (fun (Kleisli f, x) -> f x)
    
        // ArrowPlus
        static member inline Empty (output: Kleisli<'T,'``Monad<'U>``>, mthd: Empty) = Kleisli (fun _ -> Empty.Invoke ())
        static member inline ``<|>`` (Kleisli f, Kleisli g, mthd:Append) = Kleisli (fun x -> Append.Invoke (f x) (g x))

    let runKleisli (Kleisli f) = f
    let runFunc (f: System.Func<_,_>) = f.Invoke


    type MapTuple = MapTuple with
        static member inline (?<-) (MapTuple, f, (x,y))   = (Invoke.Invoke (f, x), Invoke.Invoke (f, y)) 
        static member inline (?<-) (MapTuple, f, (x,y,z)) = (Invoke.Invoke (f, x), Invoke.Invoke (f, y), Invoke.Invoke (f, z))
    let inline mapTuple f t = (?<-) MapTuple f t
    

    let testCompile () =

        // Arrows

        let inline id' () = FSharpPlus.Operators.getCatId ()
        let inline (<<<) f g = FSharpPlus.Operators.catComp f g
        let inline (>>>) f g = FSharpPlus.Operators.catComp g f
        let inline ( *** ) f g = FSharpPlus.Operators.( *** ) f g
        let inline ( &&& ) f g = FSharpPlus.Operators.fanout f g
        let inline (|||) f g = FSharpPlus.Operators.fanin f g
        let inline (+++) f g = FSharpPlus.Operators.(+++) f g
        let inline app () = FSharpPlus.Operators.getApp ()
        let inline zeroArrow () = FSharpPlus.Operators.getEmpty ()
        let inline (<+>) f g = FSharpPlus.Operators.(<|>) f g

        // Test Categories
        let r5: List<_> = (runKleisli (id' ())) 5
        let k = Kleisli (fun y -> [y; y * 2 ; y * 3]) <<< Kleisli (fun x -> [x + 3; x * 2])
        let _8n16n24n10n20n30 = runKleisli k  5

        let _1 = (System.Func<_,_> string >>> System.Func<_,_> int).Invoke '1'



        let _tupInt5nInt5  = mapTuple (      List.max           >>>      List.min           ) ([[7;5;8]; [4;5;3]], [   [7;5;8]   ;    [4;5;3]]   )
        let _tupInt5nChar5 = mapTuple (Unchecked.defaultof<Max> >>> Unchecked.defaultof<Min>) ([[7;5;8]; [4;5;3]], [['7';'5';'8']; ['4';'5';'3']])


        // Test Arrows
        let _20n5n30n5   = runKleisli (arrFirst  <| Kleisli (fun y -> [y * 2; y * 3])) (10,5) 
        let _10n10n10n15 = runKleisli (arrSecond <| Kleisli (fun y -> [y * 2; y * 3])) (10,5)

        let _Str6 =          arr (fun x -> string (x * 2 ))  3
        let _Str8 = runFunc (arr (fun x -> string (x * 2 ))) 4
        let _Some2n4n6:option<_> = runKleisli (arr (fun y -> [y; y * 2 ; y * 3])) 2

        let _500n19 = ( (*) 100) *** ((+) 9)  <| (5,10)
        let _500n14 = ( (*) 100) &&& ((+) 9)  <| 5
        let _10x13n10x20n15x13n15x20: list<_> = runKleisli (Kleisli (fun y -> [y * 2; y * 3]) *** Kleisli (fun x -> [x + 3; x *  2] )) (5,10)
        let _10x8n10x10n15x8n15x10  : list<_> = runKleisli (Kleisli (fun y -> [y * 2; y * 3]) &&& Kleisli (fun x -> [x + 3; x *  2] )) 5

        // Test Arrow Choice
        let _Left7       = ( (+) 2) +++ ( (*) 10)   <| Choice2Of2 5
        let _7n50        = runKleisli (Kleisli (fun y -> [y; y * 2; y * 3]) ||| Kleisli (fun x -> [x + 2; x * 10] )) (Choice1Of2 5)
        let _Left5n10n15 = runKleisli (Kleisli (fun y -> [y; y * 2; y * 3]) +++ Kleisli (fun x -> [x + 3; x *  2] )) (Choice2Of2 5)

        // Test Arrow Apply
        let _7      = app () ( (+) 3 , 4)
        let _4n8n12 = runKleisli (app ()) (Kleisli (fun y -> [y; y * 2 ; y * 3]) , 4)

        // Test Arrow Plus
        let resSomeX = Kleisli (fun x -> Some x)
        let _SomeXPlusZero: option<_> = runKleisli (resSomeX <+> zeroArrow ()) 10

        ()
    *)
    ()

module NumericLiteralG =
    
    let inline FromZero () = Zero.Invoke ()
    let inline FromOne  () = One.Invoke  ()
    let inline FromInt32  (i: int   ) = FromInt32.Invoke i
    let inline FromInt64  (i: int64 ) = FromInt64.Invoke i
    // TODO v2
    // let inline FromString (i: string) = fromBigInt <| System.Numerics.BigInteger.Parse i

// TODO v2
// open MathNet.Numerics

module Numerics = 
    // TODO v2
    (*
    [<Test>]
    let genericMath () = 
        let argUint        : uint32      =              42G
        let argInt         :    int      =         -424242G
        let argBigInt      : bigint      = -42424242424242G
        let argFloat       : float       = -(42G + (42G/100G))  // -42.42
        let argFloat32     : float32     = -(42G + (42G/100G))  // -42.4199982f
        let argDecimal     : decimal     = -(42G + (42G/100G))
        let argComplex                   = Complex.mkRect (-42.42, 24.24)
        let argComplex32                 = Complex32.mkRect (-42.42f, 24.24f)
        let argBigRational : BigRational = -42424242424242G / 42424G

        let _01 = signum' argUint
        let _02 = signum' argInt
        let _03 = signum' argBigInt
        let _04 = signum' argFloat
        let _05 = signum' argFloat32
        let _06 = signum' argDecimal
        let _07 = signum' argComplex
        let _08 = signum' argComplex32
        let r09 = signum' argBigRational

        let _11 = abs' argUint
        let _12 = abs' argInt
        let _13 = abs' argBigInt
        let _14 = abs' argFloat
        let _15 = abs' argFloat32
        let _16 = abs' argDecimal
        let _17 = abs' argComplex
        let _18 = abs' argComplex32
        let r19 = abs' argBigRational

        let (_20: int * char * int * char * int * char * int * char * int * char) = maxValue

        Assert.That (r09 * r19, Is.EqualTo (argBigRational))
    *)

    [<Struct>]
    type GuidId<'t> =
        | Id of Guid

    [<Test>]
    let zeroOfDifferentTypes () = 
        let _01 = zero<int option>
        areEqual None _01
        let _02 = zero<GuidId<int> option>
        areEqual None _02
        let _03 = zero<int voption>
        areEqual ValueNone _03
        let _04 = zero<GuidId<int> voption>
        areEqual ValueNone _04







module Conversions =
    let test =
        // TODO v2
        (*
        // Generic op_Explicit
        let _302: float  = explicit 302
        let _303: float  = explicit "303"
        let _304: char   = explicit "F"
        let _214: unativeint = explicit 2147483648I
        let inline _f () : 't = if true then explicit 42M else explicit 42.0f
        *)
        ()

module BitConverter =
    [<Test>]
    let roundtrips () =
        let a0 = -79800210978L
        let b0 = -798021978
        let c0 = -79872.8
        let d0 = -79872.7969f
        let e0 = 43u
        let f0 = -45s
        let g0 = "this is just a String"
        let h0 = true
        let i0 = 'h'

        // TODO v2
        (*
        Assert.That ((a0 = (a0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((b0 = (b0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((c0 = (c0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((d0 = (d0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((e0 = (e0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((f0 = (f0 |> toBytes |> ofBytes)), Is.True)
        Assert.That (("74-68-69-73-20-69-73-20-6A-75-73-74-20-61-20-53-74-72-69-6E-67" = (g0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((h0 = (h0 |> toBytes |> ofBytes)), Is.True)
        Assert.That ((i0 = (i0 |> toBytes |> ofBytes)), Is.True)
        *)
        ()

module Sequences =

    let test =
        let stack = new Collections.Generic.Stack<_> ([1;2;3])

        // TODO v2
        // let _twoSeqs = plus (seq [1;2;3]) (seq [4;5;6])
        // TODO v2
        // let _sameSeq = plus (getZero () ) (seq [4;5;6])

        // TODO v2
        // let _seqFromLst: _ seq = ofList [1;2;3;4]
        let _seqFromLst' = toSeq [1;2;3;4]
        let _seqFromOpt  = toSeq (Some 1)

        let _singletonList: _ list = result 1
        let _singletonSeq : _ seq  = result 1

        // This stopped compiling, but actually it's the right thing, before was returning a seq<_>
        (*
        let mappedstack = map string stack
        *)
        
        // TODO v2
        // let _stackGroup  = groupBy ((%)/> 2) stack

        // TODO v2
        // let _r03 = filter ((=) 3) stack

        // TODO v2
        (*
        // Test Seq Monad
                        
        let _rseq =
            monad {
                let! x1 = seq [1;2]
                let! x2 = seq [10;20]
                return ((+) x1 x2) }
        *)

        // TODO v2
        (*
        // Test Seq Comonad

        let lst    = seq [1;2;3;4;5]
        let _elem1 = head       lst
        let _tails = duplicate  lst
        let _lst  = extend head lst

        // Test MonadPlus
        let getLine    = async { return System.Console.ReadLine () }
        let putStrLn x = async { printfn "%s" x}

        let inline sequence ms =
            let k m m' = m >>= fun (x:'a) -> m' >>= fun (xs:seq<'a>) -> (result :seq<'a> -> 'M) (seq {yield x; yield! xs})
            Array.foldBack k (Seq.toArray ms) ((result :seq<'a> -> 'M) (Seq.empty))

        let inline mapM f as' = sequence (Seq.map f as')

        let _nameAndAddress = mapM (fun x -> putStrLn x >>= fun _ -> getLine) (seq ["name";"address"])

        let _pythags = monad.plus {
          let! z = seq [1..50]
          let! x = seq [1..z]
          let! y = seq [x..z]
          if (x*x + y*y = z*z) then return (x, y, z) else () }

        let _ = monad.plus {
          let! z = seq [1..50]
          for x in seq [1..z]  do
          for y in seq [x..z]  do
          where (x*x + y*y = z*z)
          yield (x, y, z)}

        let _res123123 = (seq [1;2;3]) <|> (seq [1;2;3])
        let _allCombinations = sequence (seq [seq ['a';'b';'c']; seq ['1';'2']])
        *)
        ()



module ShouldNotCompile =
    let stack = new Collections.Generic.Stack<_> ([1;2;3])

    // This should not compile. TODO find out how to test that it keeps failing
    (*
    let twoStacks = plus stack stack
    let twoSeqs'  = plus (seq [1;2;3]) [4;5;6]
    let twoSeqs'' = plus [1;2;3] (seq [4;5;6])
    let (stackFromLst:_ Collections.Generic.Stack) = ofList [1;2;3;4]
    let tails' = duplicate stack
    let stk'  = extend head stack
    *)

    // This should not compile, it started failing, at least at f80ad7e6, now unfortunately it compiles again, todo find out since when
    // TODO v2
    // let sortedStack = sortBy  string    stack

    // This should not compile ??? (but it does)
    let r10' = foldBack (+) stack 0
    let r123 = toList stack

    // This should not compile (but it does)
    let resNone'' = sequence (new Collections.Generic.Stack<_>([Some 3; None; Some 1]))

    // this compiles but it requires a type annotation, but
    // thanks to https://github.com/Microsoft/visualfsharp/pull/4170
    // in F# 4.1 versions released as of 2018 it won't be required
    // TODO v2
    (*
    let pythags = monad {
      let! z = seq [1..50]
      let! x = seq [1..z]
      let! y = seq [x..z]
      do! (guard (x*x + y*y = z*z) : _ seq)
      return (x, y, z)}
    *)
    ()




module ApplicativeInference =
    (*

    // test applicative from monad
    let inline liftM2 f m1 m2 = m1 >>= fun x1 -> m2 >>= fun x2 -> result (f x1 x2)
    let inline ap     x y     = liftM2 id x y
    let res2n4n8 = result pown </ap/> result 2. <*> [1;2;3]

    let res9n5   = map ((+) 1) (ZipList(seq [8;4]))
    let res18n24 = result (+) <*> ZipList(seq [8;4]) <*> ZipList(seq [10;20])

    open FSharpPlus.Math.Generic

    let res6n7n8 = result (+) <*> result 5G <*> ZipList [1;2;3]
    let res18n14 = result (+) <*> ZipList(seq [8;4]) <*> result 10

    open FSharpPlus.GenericBuilders // for applicative brackets

    let res3n4''  = iI ((+) 2) [1;2] Ii
    let res3n4''' = iI (+) (result 2) [1;2] Ii                              // *1
    let res18n24' = iI (+) (ZipList(seq [8;4])) (ZipList(seq [10;20])) Ii
    // let res6n7n8' = iI (+) (result 5G      ) (ZipList [1;2;3]     ) Ii   // *1, *2
    let res18n14' = iI (+) (ZipList(seq [8;4])) (result 10           ) Ii

    let safeDiv x y = if y = 0 then None else Some (x </div/> y)
    let resSome3    = join (iI safeDiv (Some 6) (Some 2) Ii)
    let resSome3'   =       iI safeDiv (Some 6) (Some 2) Ji

    let safeDivBy y = if y = 0 then None else Some (fun x -> x </div/> y)
    let resSome2  = join (result safeDivBy  <*> Some 4G) <*> Some 8G
    let resSome2' = join (   iI safeDivBy (Some 4G) Ii) <*> Some 8G

    let resSome2'' = iI safeDivBy (Some 4G) J (Some 8G) Ii
    let resNone = iI safeDivBy (Some 0G) J (Some 8G) Ii
    let res16n17   = iI (+) (iI (+) (result 4) [2;3] Ii ) (result 10: _ list) Ii   // *1

    // *1 These lines fails when Apply.Invoke has no 'or ^'``Applicative<'U>`` ' (output) constraint.
    // *2 F# 4.1 regression



    *)
    ()


module Curry =
    (*

    [<Test>]
    let curryTest () =
        let f1  (x: Tuple<_>) = [x.Item1]
        let f2  (x, y)    = [x + y]
        let f3  (x, y, z) = [x + y + z]
        let f7  (t1, t2, t3, t4, t5, t6, t7) = [t1+t2+t3+t4+t5+t6+t7]
        let f8  (t1, t2, t3, t4, t5, t6, t7: float, t8: char) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8]
        let f9  (t1, t2, t3, t4, t5, t6, t7: float, t8: char, t9: decimal) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9]
        let f15 (t1, t2, t3, t4, t5, t6, t7: float, t8: char, t9: decimal, t10, t11, t12, t13, t14, t15) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12+t13+t14+t15]
        let f16 (t1, t2, t3, t4, t5, t6, t7: float, t8: char, t9: decimal, t10, t11, t12, t13, t14, t15, t16) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12+t13+t14+t15+t16]
        let f17 (t1, t2, t3, t4, t5, t6, t7: float, t8: char, t9: decimal, t10, t11, t12, t13, t14, t15, t16, t17) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12+t13+t14+t15+t16+t17]

        let _x1  = curryN f1 100
        let _x2  = curryN f2 1 2
        let _x3  = curryN f3 1 2 3
        let _x7  = curryN f7 1 2 3 4 5 6 7
        let _x8  = curryN f8 1 2 3 4 5 6 7. '8'
        let _x9  = curryN f9 1 2 3 4 5 6 7. '8' 9M
        let _x15 = curryN f15 1 2 3 4 5 6 7. '8' 9M 10 11 12 13 14 15
        let _x16 = curryN f16 1 2 3 4 5 6 7. '8' 9M 10 11 12 13 14 15 16
        let _x17 = curryN f17 1 2 3 4 5 6 7. '8' 9M 10 11 12 13 14 15 16 17

        Assert.Pass ()

    [<Test>]
    let uncurryTest () =
        let g2  x y   = [x + y]
        let g3  x y z = [x + y + z]
        let g7  a b c d e f g = [a + b + c + d + e + f + g]
        let g8  t1 t2 t3 t4 t5 t6 (t7: float) (t8: char) = [t1+t2+t3+t4+t5+t6+ int t7 + int t8]
        let g9  t1 t2 t3 t4 t5 t6 (t7: float) (t8: char) (t9: decimal)  = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9]
        let g12 t1 t2 t3 t4 t5 t6 (t7: float) (t8: char) (t9: decimal) t10 t11 t12 = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12]
        let g15 t1 t2 t3 t4 t5 t6 (t7: float) (t8: char) (t9: decimal) t10 t11 t12 t13 t14 t15 = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12+t13+t14+t15]
        let g16 t1 t2 t3 t4 t5 t6 (t7: float) (t8: char) (t9: decimal) t10 t11 t12 t13 t14 t15 t16 = [t1+t2+t3+t4+t5+t6+ int t7 + int t8+ int t9+t10+t11+t12+t13+t14+t15+t16]

        let _y1  = uncurryN string (Tuple<_> 1)
        let _y2  = uncurryN g2 (1, 2)
        let _y3  = uncurryN g3 (1, 2, 3)
        let _y7  = uncurryN g7 (1, 2, 3, 4, 5, 6, 7)
        let _y8  = uncurryN g8 (1, 2, 3, 4, 5, 6, 7. , '8')
        let _y9  = uncurryN g9 (1, 2, 3, 4, 5, 6, 7. , '8', 9M)
        let _y12 = uncurryN g12 (1, 2, 3, 4, 5, 6, 7. , '8', 9M, 10 , 11, 12)
        let _y15 = uncurryN g15 (1, 2, 3, 4, 5, 6, 7. , '8', 9M, 10 , 11, 12, 13, 14, 15)
        let _y16 = uncurryN g16 (1, 2, 3, 4, 5, 6, 7. , '8', 9M, 10 , 11, 12, 13, 14, 15, 16)

        Assert.Pass ()



    *)
    ()


module Memoization =

    [<Test>]
    let memoization () =
        let effs = ResizeArray ()

        let f x                       = printfn "calculating"; effs.Add "f"; string x
        let g x (y:string) z : uint32 = printfn "calculating"; effs.Add "g"; uint32 (x * int y + int z)
        let h (x: int) (y: int) (z: int) = printfn "calculating"; effs.Add "h"; new System.DateTime (x, y, z)
        let sum2 (a:int)       = printfn "calculating"; effs.Add "sum2"; (+) a
        let sum3 a (b:int) c   = printfn "calculating"; effs.Add "sum3"; a + b + c
        let sum4 a b c d : int = printfn "calculating"; effs.Add "sum4"; a + b + c + d

        // memoize them
        let msum2 = memoizeN sum2
        let msum3 = memoizeN sum3
        let msum4 = memoizeN sum4
        let mf    = memoizeN f
        let mg    = memoizeN g
        let mh    = memoizeN h

        // check memoization really happens
        let _v1  = msum2 1 1
        let _v2  = msum2 1 1
        let _v3  = msum2 2 1
        let _v4  = msum3 1 2 3
        let _v5  = msum3 1 2 3
        let _v6  = msum4 3 1 2 3
        let _v7  = msum4 3 1 2 3
        let _v8  = msum4 3 5 2 3
        let _v9  = mf 3M
        let _v10 = mf 3M
        let _v11 = mg 4 "2" 3M
        let _v12 = mg 4 "2" 3M
        let _v13 = mh 2010 1 1
        let _v14 = mh 2010 1 1

        Assert.That (effs.ToArray (), Is.EqualTo ([|"sum2"; "sum2"; "sum3"; "sum4"; "sum4"; "f"; "g"; "h"|]))


    (* TODO v2: FS3559 implicit obj inference on null arguments
    [<Test>]
    let memoizeAcceptsNullArgument () =
        let f x y = ""
        let mf = memoizeN f
        let _ = mf null null  // should not throw
        ()
    *)



// Old code, no longer used but still interesting to see if it still compiles

module Ratio =
    
    // Strict version of math operators
    let inline internal ( +.) (a: 'Num) (b: 'Num) : 'Num = a + b
    let inline internal ( -.) (a: 'Num) (b: 'Num) : 'Num = a - b
    let inline internal ( *.) (a: 'Num) (b: 'Num) : 'Num = a * b

    // TODO v2: toBigInt is not available in FSharpPlus.HKT
    let inline whenIntegral (_: 'a) = ()

    (* TODO v2: gcd uses getZero, which in FSharpPlus.HKT is not typed as 'Integral
    let inline internal gcd x y : 'Integral =
        let zero = getZero ()
        let rec loop a b =
            if b = zero then a
            else loop b (a % b)
        if (x, y) = (zero, zero) then failwith "gcd 0 0 is undefined"
        else loop (Abs.Invoke x) (Abs.Invoke y)
    *)

    type Ratio<'Integral> =
        struct
            val Numerator   : 'Integral
            val Denominator : 'Integral
            new (numerator: 'Integral, denominator: 'Integral) = {Numerator = numerator; Denominator = denominator}
        end
        override this.ToString () = this.Numerator.ToString () + " % " + this.Denominator.ToString ()

    (* TODO v2: ratio and the Ratio operators depend on gcd, which uses getZero
    let inline internal ratio (a: 'Integral) (b: 'Integral) : Ratio<'Integral> =
        whenIntegral a
        let zero = getZero ()
        if b = zero then failwith "Ratio.%: zero denominator"
        let (a, b) = if b < zero then (-a, -b) else (a, b)
        let gcd = gcd a b
        Ratio (a / gcd, b / gcd)

    let inline internal Ratio (x, y) = x </ratio/> y

    let inline internal numerator   (r: Ratio<_>) = r.Numerator
    let inline internal denominator (r: Ratio<_>) = r.Denominator

    type Ratio<'Integral> with
        static member inline (/) (a: Ratio<_>, b: Ratio<_>) = (a.Numerator *. b.Denominator) </ratio/> (a.Denominator *. b.Numerator)                                              
        static member inline (+) (a: Ratio<_>, b: Ratio<_>) = (a.Numerator *. b.Denominator +. b.Numerator *. a.Denominator) </ratio/> (a.Denominator *. b.Denominator)
        static member inline (-) (a: Ratio<_>, b: Ratio<_>) = (a.Numerator *. b.Denominator -. b.Numerator *. a.Denominator) </ratio/> (a.Denominator *. b.Denominator)
        static member inline ( * ) (a: Ratio<_>, b: Ratio<_>) = (a.Numerator *. b.Numerator) </ratio/> (a.Denominator *. b.Denominator)

        static member inline Abs        (r: Ratio<_>) = (Abs.Invoke    (numerator r)) </ratio/> (denominator r)
        static member inline Signum     (r: Ratio<_>) = (Signum.Invoke (numerator r)) </ratio/> (One.Invoke ())
        static member inline FromBigInt (x: bigint) = FromBigInt.Invoke x </ratio/> (One.Invoke ())
        static member inline (~-)       (r: Ratio<_>) = -(numerator r) </ratio/> (denominator r)
    *)


    let (|Ratio|) (ratio:Ratio<_>) = (ratio.Numerator, ratio.Denominator)

type Rational = Ratio.Ratio<bigint>

(* TODO v2: legacy testCompileOldCode depends on FSharpPlus.Operators (negate, divRem) and FSharpPlus.Math, not in FSharpPlus.HKT
module testCompileOldCode =
    open Ratio

    open FSharpPlus.Math.Generic

    let inline negate (x:'Num) :'Num = FSharpPlus.Operators.negate x
    let inline (~-)   (x:'Num) :'Num = FSharpPlus.Operators.negate x


    let inline div (a:'Integral) b :'Integral =
        whenIntegral a
        let (a,b) = if b < 0G then (-a,-b) else (a,b)
        (if a < 0G then (a - b + 1G) else a) / b

    let inline quot (a: 'Integral) (b: 'Integral) : 'Integral = whenIntegral a; a / b
    let inline rem  (a: 'Integral) (b: 'Integral) : 'Integral = whenIntegral a; a % b
    let inline quotRem a b : 'Integral * 'Integral = whenIntegral a; FSharpPlus.Operators.divRem a b
    let inline mod'   a b : 'Integral = whenIntegral a; ((a % b) + b) % b  
    let inline divMod D d : 'Integral * 'Integral =
        let q, r = quotRem D d
        if (r < 0G) then
            if (d > 0G) then (q - 1G, r + d)
            else             (q + 1G, r - d)
        else (q, r)

    
    // let inline (%) (a:'Integral) (b:'Integral) :Ratio<'Integral> = a </ratio/> b
    // let inline fromRational (x:Rational) :'Fractional = FSharpPlus.Operators.fromRational x
    // let inline whenFractional a = let _ = if false then fromRational (1I % 1I) else a in ()
    let inline (/) (a:'Fractional) (b:'Fractional) :'Fractional = a / b
    let inline recip x :'Fractional = 1G / x

    // Exp functions
    let inline ( **^ ) (x: 'Num) (n: 'Integral)  = 
        whenIntegral n
        let rec f a b n = if n == 0G then a else f (b * a) b (n - 1G)
        if (n < 0G) then failwith "Negative exponent" else f 1G x n
    let inline ( **^^ ) (x:'Fractional) (n:'Integral) = if n >= 0G then x**^n else recip (x**^(negate n))
*)

module Choosei =
    [<Test>]
    let choosei () =
        let someIfIndexEven i x =
            if i % 2 = 0 then Some x
            else None
        let l = (choosei someIfIndexEven [1;2;3;4;5]) 
        areEqual [1;3;5] l
        Assert.That (Some l, Is.InstanceOf<Option<Microsoft.FSharp.Collections.List<int>>> ())
        
        let a = (choosei someIfIndexEven [|1;2;3;4;5|]) 
        areEqual [|1;3;5|] a
        Assert.That (Some a, Is.InstanceOf<Option<int[]>> ())
        
        let s =(choosei someIfIndexEven (seq [1;2;3;4;5])) 
        areEqual (seq [1;3;5]) s
        Assert.That (Some s, Is.InstanceOf<Option<Microsoft.FSharp.Collections.seq<int>>> ())
        
        let m = (choosei someIfIndexEven (Map [1,2;2,3;3,4])) 
        areEqual (Map [2,3]) m
        Assert.That (Some m, Is.InstanceOf<Option<Microsoft.FSharp.Collections.Map<int, int>>> ())
        
        // correct overload:
        SideEffects.reset ()
        areEquivalent [1;3;5] (ChooseIndexed.InvokeOnInstance someIfIndexEven (WrappedListD [1..5]))
        areEqual ["Using WrappedListD's ChooseIndexed"] (SideEffects.get ())
        SideEffects.reset ()
        areEquivalent [1;3;5] (choosei someIfIndexEven (WrappedListD [1..5]))
        areEqual ["Using WrappedListD's ChooseIndexed"] (SideEffects.get ())
        
        SideEffects.reset ()
        (ChooseIndexed.InvokeOnInstance someIfIndexEven (WrappedSeqD [1..5])) |> ignore
        areEqual ["Using WrappedSeqD's ChooseIndexed"] (SideEffects.get ())
        SideEffects.reset ()
        (choosei someIfIndexEven (WrappedSeqD [1..5])) |> ignore
        areEqual ["Using WrappedSeqD's ChooseIndexed"] (SideEffects.get ())

module lift3 = 
    [<Test>]
    let NonEmptySeqLift3 () =
        // NonEmptySeq
        NonEmptySeq.lift3 (fun x y z -> x + y + z) (NonEmptySeq.ofList[1;2]) (NonEmptySeq.ofList[7;11]) (NonEmptySeq.ofList[22;33]) 
        |> areEqual (NonEmptySeq.ofList[30; 41; 34; 45; 31; 42; 35; 46])
    
    [<Test>]
    let CorrectOverload () =
        let sumOfThree x y z = x + y + z
        
        // correct overload:
        SideEffects.reset ()
        areEquivalent [3] (Lift3.InvokeOnInstance sumOfThree (WrappedListD [1]) (WrappedListD [1]) (WrappedListD [1]))
        areEqual ["Using WrappedListD's Lift3"] (SideEffects.get ())
        
        SideEffects.reset ()
        (Lift3.InvokeOnInstance sumOfThree (WrappedSeqD [1]) (WrappedSeqD [1]) (WrappedSeqD [1])) |> ignore
        areEqual ["Using WrappedSeqD's Lift3"] (SideEffects.get ())
        
