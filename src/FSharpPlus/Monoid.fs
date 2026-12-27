// =============================================================================
// Adapted from @gusty's miniFSharpPlus, used as the FS-1043 compiler test:
// https://github.com/dotnet/fsharp/blob/main/tests/FSharp.Compiler.ComponentTests/Conformance/Types/TypeConstraints/ExtensionConstraints/testFiles/MiniFSharpPlusExtensionSRTP.fs
//
// The defaults pattern (used by every type class in this assembly):
//   type Marker = class end                        one marker class per operation
//   module DefaultN = type Marker with ...         fallbacks, lower N = higher priority
//   module Invoker =
//       open DefaultN ...                          defaults come into scope first
//       type Option<'t> with ...                   specific instances, declared later, win
//       type Marker with static member Invoke ...  searches (^T or Marker)
// =============================================================================
namespace FSharpPlus

open System
open System.Text
open FSharp.Core.CompilerServices

[<AutoOpen>]
module Monoid =
    type Zero = class end

    [<AutoOpen>]
    module Default4 =
        type Zero with
            [<AllowOverloadOnReturnType>]
            static member inline get_Zer0 () = (^t : (static member Empty : ^t) ()) : 't

    [<AutoOpen>]
    module Default3 =
        type Zero with
            [<AllowOverloadOnReturnType>]
            static member inline get_Zer0 () = LanguagePrimitives.GenericZero : 't

    [<AutoOpen>]
    module Default1 =
        type Zero with static member inline get_Zer0 () = (^t : (static member Zer0 : ^t) ()) : 't

    [<AutoOpen>]
    module Invoker =

        type List<'t>                     with static member get_Zer0 () = []
        type 'T ``[]``                    with static member get_Zer0 () = [||]
        type Option<'T>                   with static member get_Zer0 () = None
        type ValueOption<'T>              with static member get_Zer0 () = ValueNone
        type Unit                         with static member Zer0 = ()
        type Boolean                      with static member Zer0 = false
        type Set<'t when 't : comparison> with static member get_Zer0 () = Set.empty
        type String                       with static member Zer0 = ""
        type StringBuilder                with static member Zer0 = StringBuilder ()

        type Zero with
            static member inline Invoke () : 't =
                let inline call_2 (_: ^a, _: ^b) = ((^a or ^b) : (static member Zer0 : ^b) ())
                let inline call (a: 'a) = call_2 (a, Unchecked.defaultof<'r>) : 'r
                call Unchecked.defaultof<Zero>

        and ('t1 * 't2) with static member inline get_Zer0 () = (Zero.Invoke (), Zero.Invoke ())
        and ('t1 * 't2 * 't3) with static member inline get_Zer0 () = (Zero.Invoke (), Zero.Invoke (), Zero.Invoke ())
        and struct ('t1 * 't2) with static member inline get_Zer0 () = struct (Zero.Invoke (), Zero.Invoke ())

[<AutoOpen>]
module Semigroup =
    type Plus = class end

    [<AutoOpen>]
    module Default3 = type Plus with static member inline ``+`` (x: 'Plus, y: 'Plus) = (^Plus : (static member (<|>) : _ * _ -> _) x, y) : ^Plus
    [<AutoOpen>]
    module Default2 = type Plus with static member inline ``+`` (x: 'Plus, y: 'Plus) = x + y : ^Plus

    [<AutoOpen>]
    module Invoker =
        open Default3
        open Default2

        type List<'T> with static member (++) (x1: list<'T>, x2: list<'T>) = List.append x1 x2
        type 'T ``[]`` with static member (++) (x1: 'T[], x2: 'T[]) = Array.append x1 x2
        type Unit with static member (++) ((), ()) = ()
        type Boolean with static member (++) (x: bool, y: bool) = x <> y
        type Set<'t when 't : comparison> with static member (++) (x: Set<_>, y) = Set.union x y
        type StringBuilder with static member (++) (x: StringBuilder, y: StringBuilder) = StringBuilder().Append(x).Append(y)

        type Plus with static member inline ``+`` (x: 'Plus, y: 'Plus) = x ++ y : ^Plus
        and Plus with
            static member inline Invoke (x: 'Plus) (y: 'Plus) : 'Plus =
                let inline call (_mthd: ^M, input1: ^I, input2: ^I) = ((^M or ^I) : (static member ``+`` : _ * _ -> _) input1, input2)
                call (Unchecked.defaultof<Plus>, x, y)

        and Option<'T> with
            static member inline (++) (x: option<'t>, y: option<'t>) =
                match x, y with
                | Some a, Some b -> Some (Plus.Invoke a b)
                | Some a, None -> Some a
                | None, Some b -> Some b
                | _ -> None

        and Result<'t, 'e> with
            static member inline (++) (x: Result<'T, 'E>, y: Result<'T, 'E>) =
                match x, y with
                | Ok a, Ok b -> Ok (Plus.Invoke a b)
                | Ok a, Error _ -> Ok a
                | Error _, Ok b -> Ok b
                | Error a, Error b -> Error (Plus.Invoke a b)

        and ('t1 * 't2) with static member inline (++) ((x1, x2), (y1, y2)) = (Plus.Invoke x1 y1, Plus.Invoke x2 y2)
        and ('t1 * 't2 * 't3) with static member inline (++) ((x1, x2, x3), (y1, y2, y3)) = (Plus.Invoke x1 y1, Plus.Invoke x2 y2, Plus.Invoke x3 y3)
        and struct ('t1 * 't2) with static member inline (++) (struct (x1, x2), struct (y1, y2)) = struct (Plus.Invoke x1 y1, Plus.Invoke x2 y2)
