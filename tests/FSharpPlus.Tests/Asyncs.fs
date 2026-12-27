namespace FSharpPlus.Tests

module Async =

    open System
    open System.Threading
    open System.Threading.Tasks
    open NUnit.Framework
    open FSharpPlus
    open FSharpPlus.Data
    open FSharpPlus.Extensions
    
    exception TestException of string
    
    (* TODO v2: FS3559 implicit obj inference on these Async extensions
    type Async with
        static member AsTaskAndWait computation =
            let t = Async.AsTask computation
            Task.WaitAny t |> ignore
            t

        static member WhenAll (source: Async<'T> seq) = source |> Seq.map Async.AsTask |> Task.WhenAll |> Async.Await
    *)


    module AsyncTests =

        let createAsync isFailed delay (value: 'T) =
            if not isFailed && delay = 0 then async.Return value
            else
                async {
                    let excn = TestException (sprintf "Ouch, can't create: %A" value)
                    excn.Data.Add("key", value)
                    if delay = 0 then do! Async.raise excn
                    do! Async.Sleep delay
                    if isFailed then do! Async.raise excn
                    return value }


        (* TODO v2: these tests use the Async extensions commented out above
        [<Test>]
        let testAsyncZip () =
            let t1 = createAsync true 0 1
            let t2 = createAsync true 0 2
            let t3 = createAsync true 0 3

            // A genuinely cancelled async: Async.Await no longer surfaces a cancelled Task as a
            // cancellation, it raises TaskCanceledException (fslang-suggestions #840).
            let t4 : Async<int> = Async.FromContinuations (fun (_, _, cc) -> cc (OperationCanceledException ()))

            let t5 = createAsync false 0 5
            let t6 = createAsync false 0 6

            let t12 =    Async.WhenAll [t1; t2]
            let t12t12 = Async.WhenAll [t12; t12]
            let t33    = Async.WhenAll [t3; t3]

            let t12123 = Async.zip3 t12t12 t33 t4
            let ac1 =
                try
                    Async.AsTaskAndWait(t12123).Exception.InnerExceptions |> Seq.map (fun x -> x.Data["key"] :?> int)
                with e ->
                    failwithf "Failure in testAsyncZip. Async status is %A . Exception is %A" (Async.AsTaskAndWait t12123).Status e

            Assert.That (ac1, Is.EquivalentTo ([1; 2; 1; 2; 3]), "Async.zip(3) should add only non already existing exceptions.")

            let t13 = Async.zip3 (Async.zip t1 t3) t4 (Async.zip t5 t6)
            Assert.That (Async.AsTaskAndWait(t13).IsFaulted, Is.EqualTo true, "Async.zip(3) between a value, an exception and a cancellation -> exception wins.")
            let ac2 = Async.AsTaskAndWait(t13).Exception.InnerExceptions |> Seq.map (fun x -> x.Data["key"] :?> int)
            Assert.That (ac2, Is.EquivalentTo ([1; 3]), "Async.zip between 2 exceptions => both exceptions returned, even after combining with cancellation and values.")

        [<Test>]
        let testAsyncZipAsync () =
            let t1 = createAsync true 20 1
            let t2 = createAsync true 10 2
            let t3 = createAsync true 30 3

            // A genuinely cancelled async: Async.Await no longer surfaces a cancelled Task as a
            // cancellation, it raises TaskCanceledException (fslang-suggestions #840).
            let t4 : Async<int> = Async.FromContinuations (fun (_, _, cc) -> cc (OperationCanceledException ()))

            let t5 = createAsync false 20 5
            let t6 = createAsync false 10 6

            let t12 =    Async.WhenAll [t1; t2]
            let t12t12 = Async.WhenAll [t12; t12]
            let t33    = Async.WhenAll [t3; t3]

            let t12123 = Async.zip3 t12t12 t33 t4            
            let ac1 =
                try
                    Async.AsTaskAndWait(t12123).Exception.InnerExceptions |> Seq.map (fun x -> x.Data["key"] :?> int)
                with e ->
                    failwithf "Failure in testAsyncZipAsync. Async status is %A . Exception is %A" (Async.AsTaskAndWait t12123).Status e

            Assert.That (ac1, Is.EquivalentTo ([1; 2; 1; 2; 3]), "Async.zip(3)Async should add only non already existing exceptions.")

            let t13 = Async.zip3 (Async.zip t1 t3) t4 (Async.zip t5 t6)
            Assert.That (Async.AsTaskAndWait(t13).IsFaulted, Is.EqualTo true, "Async.zip(3)Async between a value, an exception and a cancellation -> exception wins.")
            let ac2 = Async.AsTaskAndWait(t13).Exception.InnerExceptions |> Seq.map (fun x -> x.Data["key"] :?> int)
            Assert.That (ac2, Is.EquivalentTo ([1; 3]), "Async.zipAsync between 2 exceptions => both exceptions returned, even after combining with cancellation and values.")
     
        [<Test>]
        let testAsyncTraversals =
            let t1 = createAsync true  20 1
            let t2 = createAsync true  10 2
            let t3 = createAsync false 30 3

            let t123 = Async.map3 (fun x y z -> [x; y; z]) t1 t2 t3
            let t123' = transpose [t1; t2; t3]
            let t123'' = sequence [t1; t2; t3]
            Assert.That ((Async.AsTaskAndWait t123').Exception.InnerExceptions, Is.EquivalentTo ((Async.AsTaskAndWait t123).Exception.InnerExceptions), "Async.map3 (fun x y z -> [x; y; z]) t1 t2 t3 is the same as transpose [t1; t2; t3]")
            Assert.That ((Async.AsTaskAndWait t123'').Exception.InnerExceptions, Is.Not.EquivalentTo ((Async.AsTaskAndWait t123).Exception.InnerExceptions), "Async.map3 (fun x y z -> [x; y; z]) t1 t2 t3 is not the same as sequence [t1; t2; t3]")
        *)

