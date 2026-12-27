// =============================================================================
// FSharpPlus.HKT (level 3) - the HKT encoding.
// Compiler flags (set in Directory.Build.props, required right now):
//   LangVersion=preview     -> extension members solve SRTP constraints (F# 11.2, FS-1043)
//   --warnon:3559 as error  -> this file reinterprets memory with `retype`; a type variable
//                              silently inferred as obj corrupts memory (AccessViolation)
//                              instead of failing. FS3559 turns that into a compile error.
//   nowarn 42               -> `retype` uses inline IL
//
// Encoding:
//   K<'F,'a>   "brand 'F applied to 'a". Owned types implement it; primitives are retyped.
//   __         the hole. A brand is named after its type: option<__>, list<__>,
//              Console<__>, StateT<'s, option<__>, __>. Signatures read like HKTs.
//
// K-level operations (MapK, ReturnK, BindK, OfK) are resolved by SRTP through a marker
// class, as in the F#+ invoker pattern. Priority:
//   1. explicit member on the type (transformers, Coproduct: their brand hides brands)
//   2. generic fallback in `Defaults`, reusing the type's own v1-style Map/Return/(>>=)
// So primitives and user types need nothing beyond their v1-style members.
// =============================================================================
namespace FSharpPlus.HKT

open FSharpPlus

/// Brand 'F applied to 'a.
type K<'F, 'a> = interface end

/// The hole: `Console<__>` is the brand of `Console<'a>`.
type __ = interface end

[<AutoOpen>]
module Retype =
    /// Reinterprets a reference without a check. Only sound when the runtime object really
    /// is a 'd, which K-level code guarantees by pinning element types (see Defaults).
    let inline retype<'s, 'd> (x: 's) : 'd = (# "" x : 'd #)

/// Marker classes for the K-level invokers.
type MapK = class end
type ReturnK = class end
type BindK = class end
type OfK = class end

/// Lowest-priority fallbacks: for brands that hide nothing (option<__>, list<__>, user types).
/// Each one must tie the element types of the member it calls to the caller's, otherwise
/// they default to obj (FS3559) and `retype` breaks memory safety.
/// AutoOpen is required: extension members are looked up where the inline code is USED,
/// so the fallbacks must be in scope in consumer code, not only in this library.
[<AutoOpen>]
module Defaults =

    type MapK with
        /// Map's own function argument ties both element types.
        static member inline MapK (_: MapK, fx: K< ^F, 'x>, f: 'x -> 'y) : K< ^F, 'y> =
            retype ((^F : (static member Map : ^Fx * ('x -> 'y) -> ^Fy) (retype fx, f)))

    type ReturnK with
        /// Return's signature ties 'x -> F<'x>.
        static member inline ReturnK (_: ReturnK, x: 'x) : K< ^F, 'x> =
            retype ((^F : (static member Return : 'x -> ^Fx) x))

    type BindK with
        /// F<'y> is pinned through Return (never runs). (>>=) is then solved on (^Fx or ^Fy),
        /// so its input type follows. Only one such pin per inline function: F# merges
        /// same-named constraints on the same type variable, which would force 'x = 'y.
        static member inline BindK (_: BindK, m: K< ^F, 'x>, f: 'x -> K< ^F, 'y>) : K< ^F, 'y> =
            let mx : ^Fx = retype m
            let fy (x: 'x) : ^Fy =
                (if false then (^F : (static member Return : 'y -> ^Fy) Unchecked.defaultof<'y>) |> ignore)
                retype (f x)
            retype (((^Fx or ^Fy) : (static member (>>=) : ^Fx * ('x -> ^Fy) -> ^Fy) (mx, fy)))

    type OfK with
        /// K<F<__>,'x> -> F<'x>, pinned through Return.
        static member inline OfK (_: OfK, k: K< ^F, 'x>) : ^Fx =
            (if false then (^F : (static member Return : 'x -> ^Fx) Unchecked.defaultof<'x>) |> ignore)
            retype k

[<AutoOpen>]
module KOperators =

    let inline private callMapK (w: ^W, fx: K< ^F, 'x>, f: 'x -> 'y) : K< ^F, 'y> =
        ((^W or ^F) : (static member MapK : ^W * K< ^F, 'x> * ('x -> 'y) -> K< ^F, 'y>) (w, fx, f))
    let inline private callReturnK (w: ^W, x: 'x) : K< ^F, 'x> =
        ((^W or ^F) : (static member ReturnK : ^W * 'x -> K< ^F, 'x>) (w, x))
    let inline private callBindK (w: ^W, m: K< ^F, 'x>, f: 'x -> K< ^F, 'y>) : K< ^F, 'y> =
        ((^W or ^F) : (static member BindK : ^W * K< ^F, 'x> * ('x -> K< ^F, 'y>) -> K< ^F, 'y>) (w, m, f))
    let inline private callOfK (w: ^W, k: K< ^F, 'x>) : ^Fx =
        ((^W or ^F) : (static member OfK : ^W * K< ^F, 'x> -> ^Fx) (w, k))

    let inline mapK (f: 'x -> 'y) (fx: K< ^F, 'x>) : K< ^F, 'y> = callMapK (Unchecked.defaultof<MapK>, fx, f)
    let inline retK (x: 'x) : K< ^F, 'x> = callReturnK (Unchecked.defaultof<ReturnK>, x)
    let inline bindK (f: 'x -> K< ^F, 'y>) (m: K< ^F, 'x>) : K< ^F, 'y> = callBindK (Unchecked.defaultof<BindK>, m, f)

    /// Brand to native type: K<option<__>,int> -> option<int>, K<StateT<..,__>,'a> -> StateT<..,'a>.
    let inline ofK (k: K< ^F, 'x>) : ^Fx = callOfK (Unchecked.defaultof<OfK>, k)

    /// Native to brand. Primitives get a one-line ToK below; owned types just upcast.
    let inline toK (x: ^Fa) : K< ^F, 'a> = (^Fa : (static member ToK : ^Fa -> K< ^F, 'a>) x)

    /// Functor projection pinned through Map (for types with Map but no Return, e.g. DSLs).
    let inline prj (k: K< ^F, 'x>) : ^Fx =
        (if false then (^F : (static member Map : ^Fx * ('x -> 'x) -> ^Fx) (Unchecked.defaultof< ^Fx>, id)) |> ignore)
        retype k

/// Native -> brand for primitives (zero cost: K<list<__>,'x> IS a list<'x> at runtime).
/// Only flat element types: a K built by generic code with a brand as element type is NOT the
/// native nested type (its CLR generic argument is K<..>). See docs/DESIGN.md.
[<AutoOpen>]
module PrimitiveBrands =
    type Option<'t> with
        static member ToK (x: option<'x>) : K<option<__>, 'x> = retype x
    type List<'t> with
        static member ToK (x: list<'x>) : K<list<__>, 'x> = retype x
