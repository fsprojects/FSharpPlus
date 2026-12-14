// =============================================================================
// FSharpPlus.Abstractions (level 2) - user-facing functions, operators and the `monad` builder.
// Compiler flags (set in Directory.Build.props, required right now):
//   LangVersion=preview, --warnon:3559 as error, nowarn 42
// Adapted from the SimpleFSharpPlus module of @gusty's miniFSharpPlus.
// Everything is inline and monomorphized: nested results are real CLR types, zero cost.
// =============================================================================
namespace FSharpPlus

[<AutoOpen>]
module Operators =
    let inline getZero () = Zero.Invoke ()
    let inline zero< .. > = Zero.Invoke () // a type function, otherwise it doesn't capture the defaults
    let inline (++) (x: 'T) (y: 'T) : 'T = Plus.Invoke x y
    let inline plus (x: 'T) (y: 'T) : 'T = Plus.Invoke x y

    let inline result x = Return.Invoke x
    let inline map (f: 'T -> 'U) x = Map.Invoke f x
    let inline (<!>) (f: 'T -> 'U) x = Map.Invoke f x
    let inline (|>>) x (f: 'T -> 'U) = Map.Invoke f x
    let inline (<*>) f x = Apply.Invoke f x
    let inline bind (f: 'T -> '``Monad<'U>``) x : '``Monad<'U>`` = Bind.Invoke x f
    let inline (>>=) x (f: 'T -> '``Monad<'U>``) : '``Monad<'U>`` = Bind.Invoke x f

    let inline traverse f x = Traverse.Invoke x f
    let inline sequence x = Sequence.Invoke x

type MonadBuilder () =
    member inline _.Return (x: 'a) = result x
    member inline _.ReturnFrom (m: ^Ma) : ^Ma = m
    member inline _.Bind (m, f) = Bind.Invoke m f
    member inline _.Zero () = result ()
    member inline _.Delay ([<InlineIfLambda>] f: unit -> ^M) = f
    member inline _.Run ([<InlineIfLambda>] f: unit -> ^M) : ^M = f ()

[<AutoOpen>]
module MonadBuilderInstance =
    let monad = MonadBuilder ()
