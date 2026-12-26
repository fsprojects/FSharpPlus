namespace FSharpPlus.Tests

#nowarn "686"

open System
open System.Collections.ObjectModel
open FSharpPlus
open FSharpPlus.Data
open FSharpPlus.Control
open NUnit.Framework
open Helpers
// TODO v2: legacy namespaces not in HKT
// open FSharpPlus.Math.Applicative
// open CSharpLib
open System.Threading.Tasks
#if TEST_TRACE
open FSharpPlus.Internals
#endif

module Folds =

    [<Test>]
    let basicFolds () =
        #if TEST_TRACE
        Traces.reset()
        #endif
        let r1 = set [1..3] |> fold (+) 0
        // TODO v2: toSeq on a set returns FSharpSet, not list
        // let r2 = set [1..3] |> toSeq
        let r3 = ValueSome 1 |> toSeq
        let r4 = ValueSome 1 |> fold (+) 0
        // TODO v2: FS3559 implicit obj inference on Ok 1
        // let r5 = Ok 1 |> fold (+) 0
        Assert.That (r1, Is.EqualTo (6))
        // Assert.That (r2, Is.EqualTo ([1; 2; 3]))
        Assert.That (r3, Is.EqualTo ([1]))
        Assert.That (r4, Is.EqualTo (1))
        // Assert.That (r5, Is.EqualTo (1))
        #if TEST_TRACE
        Assert.That (Traces.get(), Is.EqualTo (["ToSeq seq"]))
        #endif

    [<Test>]
    let dictFolds () =
        let r1 = dict         [1, 2; 3, 4] |> fold (fun acc v -> acc + v) 0
        let r2 = readOnlyDict [1, 2; 3, 4] |> fold (fun acc v -> acc + v) 0
        let r3 = Map.ofSeq    [1, 2; 3, 4] |> fold (fun acc v -> acc + v) 0
        let r4 = dict         [1, 2; 3, 4] |> foldMap ((+) 10)
        let r5 = readOnlyDict [1, 2; 3, 4] |> foldMap ((+) 10)
        let r6 = Map.ofSeq    [1, 2; 3, 4] |> foldMap ((+) 10)
        Assert.That (r1, Is.EqualTo (6))
        Assert.That (r2, Is.EqualTo (6))
        Assert.That (r3, Is.EqualTo (6))
        Assert.That (r4, Is.EqualTo (26))
        Assert.That (r5, Is.EqualTo (26))
        Assert.That (r6, Is.EqualTo (26))

        
