namespace FSharpPlus.Data

/// <namespacedoc>
/// <summary>
/// Data contains types and modules that represent data structures designed to be used with F#+ abstractions.
/// </summary>
/// </namespacedoc>

#nowarn 1125
#nowarn 3559 // A type has beem implicitly inferred as obj

open System.ComponentModel
open FSharpPlus
open FSharpPlus.Control
open FSharpPlus.Operators


/// Monad Transformer for Cont<'R,'T>
type ContT<'r,'t> = Cont<'r,'t>



[<AutoOpen>]
module Extensions =
    type Cont<'r,'t> with
    
    #if !FABLE_COMPILER

        // type inf problem -> static member inline LiftAsync (x: Async<'T>) = Lift.Invoke (LiftAsync.Invoke x) : Cont<Async<'R>,'T>
    
        static member inline get_Ask () = Lift.Invoke (Ask.Invoke ())            : '``ContT<'MonadReader<'R,'T>,'R>``
        // type inf problem -> static member inline Local (Cont m, f: 'R1 -> 'R2)     : ContT<_,'``MonadReader<R1,'T>,'U``> = Cont <| fun c -> ((Ask.Invoke ()) >>= (fun r -> Local.Invoke f (m (Local.Invoke (konst r) << c))))
    
        static member inline get_Get () = Lift.Invoke (Get.Invoke ())          : '``ContT<'MonadState<'S, 'T>, 'S>``
        static member inline Put (x: 'S) = x |> Put.Invoke |> Lift.Invoke : '``ContT<'MonadState<'S, 'T>, unit>``

    #endif
    

/// Basic operations on ContT
module ContT =

    /// The result of running a CPS computation with the identity function as the final continuation.
    let run (Cont x: ContT<'MR, 'T>) (continuation: 'T->'MR) = x continuation : 'MR

#if !FABLE_COMPILER

    /// The result of running a CPS computation with its inner monad's 'Return' function as the final continuation.
    let inline eval (Cont x: ContT<'MR, 'T>) = x result :' MR

#endif