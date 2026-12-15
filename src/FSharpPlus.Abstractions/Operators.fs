// =============================================================================
// FSharpPlus.Abstractions (level 2) - user-facing functions, operators and the `monad` builder.
// Compiler flags (set in Directory.Build.props, required right now):
//   LangVersion=preview, --warnon:3559 as error, nowarn 42
// Adapted from the SimpleFSharpPlus module of @gusty's miniFSharpPlus.
// Everything is inline and monomorphized: nested results are real CLR types, zero cost.
// =============================================================================
namespace FSharpPlus

open FSharpPlus.Control

[<AutoOpen>]
module Operators =

    (*
    let inline getZero () = Zero.Invoke ()
    let inline zero< .. > = Zero.Invoke () // a type function, otherwise it doesn't capture the defaults
    let inline (++) (x: 'T) (y: 'T) : 'T = Plus.Invoke x y
    let inline plus (x: 'T) (y: 'T) : 'T = Plus.Invoke x y
    *)
    
    
    
    // Functor ----------------------------------------------------------------

    /// <summary>Lifts a function into a Functor.</summary>
    /// <category index="1">Functor</category>    
    let inline map (f: 'T -> 'U) x = Map.Invoke f x

    /// <summary>Lifts a function into a Functor. Same as map.
    /// To be used in Applicative Style expressions, combined with &lt;*&gt;
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (<!>) (f: 'T -> 'U) x = Map.Invoke f x

    /// <summary>
    /// Lifts a function into a Functor. Same as map.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (<<|) (f: 'T -> 'U) (x: '``Functor<'T>``) : '``Functor<'U>`` = Map.Invoke f x

    /// <summary>
    /// Lifts a function into a Functor. Same as map but with flipped arguments.
    /// To be used in pipe-forward style expressions
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (|>>) (x: '``Functor<'T>``) (f: 'T -> 'U) : '``Functor<'U>`` = Map.Invoke f x

    // Applicative ------------------------------------------------------------
    
    /// <summary>
    /// Lifts a value into a Functor. Same as return in Computation Expressions.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline result (x: 'T) : '``Functor<'T>`` = Return.Invoke x

    /// <summary>
    /// Apply a lifted argument to a lifted function: f &lt;*&gt; arg
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<*>) (f: '``Applicative<'T -> 'U>``) (x: '``Applicative<'T>``) : '``Applicative<'U>`` = Apply.Invoke f x : '``Applicative<'U>``


    // Monad -----------------------------------------------------------
    
    /// <summary>
    /// Takes a function from a plain type to a monadic value and a monadic value, and returns a new monadic value.
    /// </summary>
    /// <category index="3">Monad</category>
    let inline bind (f:'T->'``Monad<'U>``) (x:'``Monad<'T>``) :'``Monad<'U>`` = Bind.Invoke x f
    
    /// <summary>
    /// Takes a monadic value and a function from a plain type to a monadic value, and returns a new monadic value.
    /// </summary>
    /// <category index="3">Monad</category>
    let inline (>>=) (x: '``Monad<'T>``) (f: 'T->'``Monad<'U>``) : '``Monad<'U>`` = Bind.Invoke x f

    /// <summary>
    /// Takes a function from a plain type to a monadic value and a monadic value, and returns a new monadic value.
    /// </summary>
    /// <category index="3">Monad</category>
    let inline (=<<) (f: 'T->'``Monad<'U>``) (x: '``Monad<'T>``) : '``Monad<'U>`` = Bind.Invoke x f

    /// <summary>
    /// Composes left-to-right two monadic functions (Kleisli composition).
    /// </summary>
    /// <category index="3">Monad</category>
    let inline (>=>) (f: 'T->'``Monad<'U>``) (g: 'U->'``Monad<'V>``) : 'T -> '``Monad<'V>`` = fun x -> Bind.Invoke (f x) g

    /// <summary>
    /// Composes right-to-left two monadic functions (Kleisli composition).
    /// </summary>
    /// <category index="3">Monad</category>
    let inline (<=<) (g: 'b->'``Monad<'V>``) (f: 'T->'``Monad<'U>``) : 'T -> '``Monad<'V>`` = fun x -> Bind.Invoke (f x) g

    /// <summary>
    /// Equivalent to map but only for Monads.
    /// </summary>
    /// <category index="3">Monad</category>
    let inline liftM (f: 'T->'U) (m1: '``Monad<'T>``) : '``Monad<'U>``= m1 >>= (result << f)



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
