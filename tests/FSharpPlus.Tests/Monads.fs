namespace FSharpPlus.Tests

open System
open System.Collections.ObjectModel
open FSharpPlus
open FSharpPlus.Control // now required for type extensions
open FSharpPlus.Data
open NUnit.Framework
open Helpers

module Monads =
    
    [<Test>]
    let lazies () =
        let output = System.Text.StringBuilder ()
        let append (x: string) = output.Append x |> ignore

        let v5: Lazy<_> = lazy (append "5"; 5)
        Assert.That (output.Length, Is.EqualTo 0)
        let fPlus10 x   = lazy (append " + 10"; x + 10)
        Assert.That (output.Length, Is.EqualTo 0)
        let v5plus10    = v5 >>= fPlus10
        Assert.That (output.Length, Is.EqualTo 0)
        let v15 = v5plus10.Force ()
        Assert.That (string output, Is.EqualTo "5 + 10")
        Assert.That (v15, Is.EqualTo 15)

        output.Clear () |> ignore

        // TODO v2
        (*
        let v4ll: Lazy<_> = lazy (append "outer"; lazy (append "inner"; 4))
        Assert.That (output.Length, Is.EqualTo 0)
        let v4l = join v4ll
        Assert.That (output.Length, Is.EqualTo 0)
        let v4  = v4l.Force()
        Assert.That (string output, Is.EqualTo "outerinner")
        Assert.That (v4, Is.EqualTo 4)
        *)

    [<Test>]
    let mapLikes () =
        let r1 = dict [ "a", 1; "b", 2 ; "c", 3 ] >>= fun x -> dict [ "a", x + 10; "c", x + 300; "d", x + 400 ]
        Assert.That (r1, Is.EqualTo (dict [ "a", 11; "c", 303 ]))

        let r2 = readOnlyDict [ "a", 1; "b", 2 ; "c", 3 ] >>= fun x -> readOnlyDict [ "a", x + 10; "c", x + 300; "d", x + 400 ]
        Assert.That (r2, Is.EqualTo (readOnlyDict [ "a", 11; "c", 303 ]))
