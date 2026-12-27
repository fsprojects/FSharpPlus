namespace FSharpPlus.Tests

open System
open System.Collections.ObjectModel
open FSharpPlus
open FSharpPlus.Data
open FSharpPlus.Control
open NUnit.Framework
open Helpers
// TODO v2: open CSharpLib

module Monoid =
    open System.Collections
    open System.Collections.Generic

    (* TODO v2: ZipList types depend on lift2 from legacy FSharpPlus.Operators
    type ZipList<'s> = ZipList of 's seq with
        static member Return (x:'a)                               = ZipList (Seq.initInfinite (konst x))
        static member Map   (ZipList x, f: 'a->'b)                = ZipList (Seq.map f x)
        static member (<*>) (ZipList (f: seq<'a->'b>), ZipList x) = ZipList (Seq.zip f x |> Seq.map (fun (f,x) -> f x)) : ZipList<'b>
        static member inline get_Zero () = result zero            : ZipList<'a>
        static member inline (+) (x:ZipList<'a>, y:ZipList<'a>) = lift2 plus x y :ZipList<'a>
        static member ToSeq    (ZipList lst)     = lst

    type ZipList'<'s> = ZipList' of 's seq with
        static member Return (x: 'a)                                = ZipList' (Seq.initInfinite (konst x))
        static member Map   (ZipList' x, f: 'a->'b)                 = ZipList' (Seq.map f x)
        static member (<*>) (ZipList' (f: seq<'a->'b>), ZipList' x) = ZipList' (Seq.zip f x |> Seq.map (fun (f,x) -> f x)) : ZipList'<'b>
        static member inline get_Zero () = result zero              : ZipList'<'a>
        static member inline (+) (x: ZipList'<'a>, y: ZipList'<'a>) = lift2 plus x y :ZipList'<'a>
        static member inline Sum (x: seq<ZipList'<'a>>) = SideEffects.add "Using optimized Sum"; List.foldBack plus (Seq.toList x) zero : ZipList'<'a>
        static member ToSeq    (ZipList' lst)     = lst
*)

    
    (* TODO v2: uses ofSeq, groupBy and chunkBy from legacy FSharpPlus.Operators
    [<Test>]
    let seqSumDefaultCustom () =
        
        let (WrappedListB x) = Seq.sum [WrappedListB [10]; WrappedListB [15]]
        let (WrappedListC y) = Seq.sum [WrappedListC [10]; WrappedListC [15]]
        Assert.That (x, Is.EqualTo ([10;15]))
        Assert.That (y, Is.EqualTo ([10]))

        let x = [ ("a", 1); ("b", 2); ("a", 3) ]
        let y = x |> map (Seq.singleton >> (ofSeq : seq<_*_> -> Dictionary<_,_>) >> map List.singleton) |> Seq.sum
        let z = x |> map (Seq.singleton >>             dict                      >> map List.singleton) |> Seq.sum
        Assert.That (Some y, Is.InstanceOf<Option< Dictionary<string,int list>>> ())
        Assert.That (Some z, Is.InstanceOf<Option<IDictionary<string,int list>>> ())

        SideEffects.reset ()

        let quotLst123  = plus zero (ZipList [ [1];[2];[3] ])

        Assert.That ((quotLst123 |> toList), Is.EqualTo ([[1]; [2]; [3]]))
        Assert.That (SideEffects.get (), Is.EqualTo (list<string>.Empty))

        let quotLst123' = Seq.sum [zero; zero; ZipList' [ [1];[2];[3] ]]

        Assert.That ((quotLst123' |> toList), Is.EqualTo ([[1]; [2]; [3]]))
        Assert.That (SideEffects.get (), Is.EqualTo (["Using optimized Sum"]))

        let _wl = WrappedListB  [2..10]

        let _arrayGroup = groupBy ((%)/> 2) [|11;2;3;9;5;6;7;8;9;10|]
        let _listGroup  = groupBy ((%)/> 2) [ 11;2;3;9;5;6;7;8;9;10 ]
        let _seqGroup   = groupBy ((%)/> 2) (seq [11;2;3;9;5;6;7;8;9;10])

        let _arrayGroupAdj   = chunkBy ((%)/> 2) [11;2;3;9;5;6;7;8;9;10]
        
        ()
*)

    [<Test>]
    let writerMonad () =
        let struct (str, num) = monad {
            let! x = struct ("Four", 4)
            let! y = struct ("Ten", 10)
            return y - x }
        Assert.That ("FourTen", Is.EqualTo (str))
        Assert.That (6, Is.EqualTo (num))

    (* TODO v2: uses sum from legacy FSharpPlus.Operators
    [<Test>]
    let resultAndChoice () =
        let r1 = sum [Ok 1; Error "This is an error"; Ok 3]
        let r2 = sum [Choice1Of2 1; Choice2Of2 "This is an error"; Choice1Of2 3]
        Assert.That (Some r1, Is.InstanceOf<Option<Result<int, string>>> ())
        Assert.That (Some r2, Is.InstanceOf<Option<Choice<int, string>>> ())
        Assert.That (r1, Is.EqualTo (Result<int, string>.Ok 4))
        Assert.That (r2, Is.EqualTo (Choice<int, string>.Choice1Of2 4))
*)
