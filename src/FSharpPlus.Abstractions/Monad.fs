namespace FSharpPlus.Control

open System
open System.Runtime.InteropServices
open System.Text
open System.Collections.Generic
open System.Threading.Tasks
open Microsoft
open Microsoft.FSharp.Quotations

open FSharpPlus
open FSharpPlus.Internals
open FSharpPlus.Internals.Prelude

// Monad class ------------------------------------------------------------

[<AutoOpen>]
module Monad =
    type Bind = class end

    [<AutoOpen>]
    module BindInvoker =
        type Lazy<'t>                    with static member        (>>=) (source: Lazy<'T>                     , f: 'T -> Lazy<'U>     ) : Lazy<'U>                      = lazy (f source.Value).Value
        // type IEnumerable<'t>             with static member        (>>=) (source: seq<'T>                      , f: 'T -> seq<'U>      ) : seq<'U>                       = Seq.bind f source
        type Task<'t>                    with static member        (>>=) (source: Task<'T>                     , f: 'T -> Task<'U>     ) : Task<'U>                      = Task.bind f source
        // type Nullable<'t when 't : null>  with static member        (>>=) (source                               , f: 'T -> _            ) : Nullable<'U>                  = Nullable.bind f source
        type ValueTask<'T>               with static member        (>>=) (source: ValueTask<'T>                , f: 'T -> ValueTask<'U>) : ValueTask<'U>                 = ValueTask.bind f source
        type Option<'t>                  with static member        (>>=) (source                               , f: 'T -> _            ) : option<'U>                    = Option.bind   f source
        type ValueOption<'t>             with static member        (>>=) (source                               , f: 'T -> _            ) : voption<'U>                   = ValueOption.bind   f source
        type FSharp.Collections.List<'t> with static member        (>>=) (source                               , f: 'T -> _            ) : list<'U>                      = List.collect  f source
        type 't``[]``                    with static member        (>>=) (source                               , f: 'T -> _            ) : 'U []                         = Array.collect f source
        // type ('r -> 'a)                  with static member        (>>=) (source                               , k: 'T -> _            ) : 'R -> 'U                      = fun r -> k (source r) r
        type ('t1 * 't2)                      with static member inline (>>=) (       (w: 'Monoid, a: 'T)           , k: 'T -> 'Monoid * 'U)  : 'Monoid * 'U                  = let         m, b  = k a in        (Plus.Invoke w m, b)
        type struct ('t1 * 't2)               with static member inline (>>=) (struct (w: 'Monoid, a: 'T)           , k: 'T -> struct ('Monoid * 'U)) : struct ('Monoid * 'U) = let struct (m, b) = k a in struct (Plus.Invoke w m, b)
        type Async<'t>                        with static member        (>>=) (source                               , f: 'T -> _            ) : Async<'U>                     = async.Bind (source, f)
        type Result<'t, 'e>                   with static member        (>>=) (source                               , k: 'T -> _            ) : Result<'U, 'E>                = Result.bind k source
        type Choice<'t, 'e>                   with static member        (>>=) (source                               , k: 'T -> _            ) : Choice<'U, 'E>                = Choice.bind k source
        type Map<'k, 't when 'k : comparison> with static member        (>>=) (source: Map<'Key,'T>                 , f: 'T -> Map<'Key,'U> )                                 = Map.bind f source
        type Dictionary<'k, 't>               with static member        (>>=) (source: Dictionary<'Key, 'T>         , f: 'T -> Dictionary<'Key, 'U>)                          = Dictionary.bind f source
        type IDictionary<'k, 't>              with static member        (>>=) (source: IDictionary<'Key, 'T>        , f: 'T -> IDictionary<'Key, 'U>)                         = Dict.bind f source
        type IReadOnlyDictionary<'k, 't>      with static member        (>>=) (source: IReadOnlyDictionary<'Key, 'T>, f: 'T -> IReadOnlyDictionary<'Key, 'U>)                 = IReadOnlyDictionary.bind f source
 
     [<AutoOpen>]
     module BindInvoker2 = // Extension with same unqualified name as list<'t>
        type List<'t>                         with static member        (>>=) (source: ResizeArray<'T>              , f: 'T -> ResizeArray<'U>) : ResizeArray<'U>             = ResizeArray (Seq.bind (f >> seq<_>) source)

    type Bind with
        static member inline Invoke (x: '``Monad<'T>``) (f: 'T -> '``Monad<'U>``) : '``Monad<'U>`` =
            (^``Monad<'T>`` : (static member (>>=) : _ * _ -> _) x, f)


    type Join = class end
    
    module Default2 = type Join with static member inline Join (x:  '``Monad<'Monad<'T>>``) = Bind.Invoke x id : '``Monad<'T>``
    module Default1 = type Join with static member inline Join (x:  '``Monad<'Monad<'T>>``) = ((^``Monad<'Monad<'T>>`` or  ^``Monad<'T>``) : (static member Join : _ -> _) x) : '``Monad<'T>``
    
    [<AutoOpen>]
    module JoinInvoker =
        open Default2
        open Default1

        type Lazy<'t>                         with static member        Join (x: Lazy<Lazy<_>>                                    ) : Lazy<'T>                          = lazy x.Value.Value
        // type IEnumerable<'t>                  with static member        Join (x: seq<seq<_>>                                      ) : seq<'T>                           = Seq.concat x
        type Task<'t>                         with static member        Join (x: Task<Task<_>>                                    ) : Task<'T>                          = Task.join x
        type ValueTask<'t>                    with static member        Join (x: ValueTask<ValueTask<_>>                          ) : ValueTask<'T>                     = ValueTask.join x
        type Option<'t>                       with static member        Join (x                                                   ) : option<'T>                        = Option.flatten x
        type ValueOption<'t>                  with static member        Join (x                                                   ) : voption<'T>                       = ValueOption.flatten x
        type FSharp.Collections.List          with static member        Join (x: list<list<_>>                                    ) : list<'T>                          = List.concat x
        type 't``[]``                         with static member        Join (x: _ [][]                                           ) : 'T []                             = Array.concat x
        // type ('r -> 'a)                       with static member        Join (g                                                   ) : 'R -> 'T                          = fun r -> (g r) r
        type ('t1 * 't2)                      with static member inline Join (       (m1,        (m2, x))                         ) : 'Monoid * 'T                      = Plus.Invoke m1 m2, x
        type struct ('t1 * 't2)               with static member inline Join (struct (m1, struct (m2, x))                         ) : struct ('Monoid * 'T)             = Plus.Invoke m1 m2, x
        type Async<'t>                        with static member        Join (x                                                   ) : Async<'T>                         = async.Bind (x, id)
        type Result<'t, 'e>                   with static member        Join (x                                                   ) : Result<'T, 'E>                    = Result.flatten x
        type Choice<'t, 'e>                   with static member        Join (x                                                   ) : Choice<'T, 'E>                    = Choice.flatten x
        type Map<'k, 't when 'k : comparison> with static member        Join (x: Map<_, _>                                        ) : Map<'Key, 'Value>                 = Map.flatten x
        type Dictionary<'k, 't>               with static member        Join (x: Dictionary<_, Dictionary<_, _>>                  ) : Dictionary<'Key,'Value>           = Dictionary.flatten x
        type IDictionary<'k, 't>              with static member        Join (x: IDictionary<_, IDictionary<_, _>>                ) : IDictionary<'Key, 'Value>         = Dict.flatten x
        type IReadOnlyDictionary<'k, 't>      with static member        Join (x: IReadOnlyDictionary<_, IReadOnlyDictionary<_, _>>) : IReadOnlyDictionary<'Key, 'Value> = IReadOnlyDictionary.flatten x
        type List<'t>                         with static member        Join (x: ResizeArray<ResizeArray<'T>>                     ) : ResizeArray<'T>                   = ResizeArray (Seq.bind seq<_> x)
    
    type Join with   
        static member inline Invoke (source: '``Monad<Monad<'T>>``) : '``Monad<'T>`` =
            (^``Monad<Monad<'T>>`` : (static member Join : _ -> _) source)



type Return =
    inherit Default1
    static member inline InvokeOnInstance (x: 'T) = (^``Applicative<'T>`` : (static member Return : ^T -> ^``Applicative<'T>``) x)

    static member inline Invoke (x: 'T) : '``Applicative<'T>`` =
        let inline call (mthd: ^M, output: ^R) = ((^M or ^R) : (static member Return : _*_ -> _) output, mthd)
        call (Unchecked.defaultof<Return>, Unchecked.defaultof<'``Applicative<'T>``>) x
    
    

    static member        Return (_: seq<'a>        , _: Default2) = fun  x      -> Seq.singleton x : seq<'a>
    static member        Return (_: IEnumerator<'a>, _: Default2) = fun  x      -> Enumerator.upto None (fun _ -> x) : IEnumerator<'a>
    static member inline Return (_: 'R             , _: Default1) = fun (x: 'T) -> Return.InvokeOnInstance x         : 'R
    static member        Return (_: Lazy<'a>       , _: Return  ) = fun x -> Lazy<_>.CreateFromValue x : Lazy<'a>
    static member        Return (_: 'T Task        , _: Return  ) = fun x -> Task.FromResult x                    : 'T Task
    static member        Return (_: 'T ValueTask   , _: Return  ) = fun (x: 'T) -> ValueTask<'T> x                : 'T ValueTask
    static member        Return (_: 'T DmStruct1   , _: Return  ) = fun (_: 'T) -> Unchecked.defaultof<_>         : 'T DmStruct1
    static member        Return (_: option<'a>     , _: Return  ) = fun x -> Some x                               : option<'a>
    static member        Return (_  : voption<'a>  , _: Return  ) = fun x -> ValueSome x                          : voption<'a>
    static member        Return (_: list<'a>       , _: Return  ) = fun x -> [ x ]                                : list<'a>
    static member        Return (_: 'a []          , _: Return  ) = fun x -> [|x|]                                : 'a []
    static member        Return (_: 'r -> 'a       , _: Return  ) = const': 'a -> 'r -> _
    static member inline Return (_:  'm * 'a       , _: Return  ) = fun (x: 'a) -> (Zero.Invoke (): 'm), x
    static member inline Return (_: struct ('m * 'a), _: Return ) = fun (x: 'a) -> struct ((Zero.Invoke (): 'm), x)
    static member        Return (_: 'a Async       , _: Return  ) = fun (x: 'a) -> async.Return x
    static member        Return (_: Result<'a,'e>  , _: Return  ) = fun x -> Ok x                                 : Result<'a,'e>
    static member        Return (_: Choice<'a,'e>  , _: Return  ) = fun x -> Choice1Of2 x                         : Choice<'a,'e>
    #if !FABLE_COMPILER
    static member        Return (_: Expr<'a>       , _: Return  ) = fun x -> Expr.Cast<'a> (Expr.Value (x: 'a))
    #endif
    static member        Return (_: ResizeArray<'a>, _: Return  ) = fun x -> ResizeArray<'a> (Seq.singleton x)

    //Restricted
    static member        Return (_: string         , _: Return  ) = fun (x: char) -> string x : string
    static member        Return (_: StringBuilder  , _: Return  ) = fun (x: char) -> new StringBuilder (string x) : StringBuilder
    static member        Return (_: 'a Set         , _: Return  ) = fun (x: 'a  ) -> Set.singleton x
    static member        Return (_: 'a HashSet     , _: Return  ) = fun (x: 'a  ) -> HashSet.singleton x


type Delay =
    inherit Default1
    
    // type inf problem here -> static member inline Delay (_mthd: Default3, x: unit-> ^``Monad<'T>``                                 , _: Default1) = Bind.Invoke (Return.Invoke ()) x : ^``Monad<'T>``
    
    static member inline Delay (_mthd: Default1, x: unit-> ^I                                             , _: Delay   ) = (^I : (static member Delay : _->_) x) : ^I
    static member inline Delay (_mthd: Default1, _: unit-> ^t when  ^t : null and ^t  : struct            , _          ) = ()

    static member        Delay (_mthd: Default2, x: unit-> _                                              , _          ) = Seq.delay x      : seq<'T>
    static member        Delay (_mthd: Default2, x: unit-> 'R -> _                                        , _          ) = (fun s -> x () s): 'R -> _
    static member        Delay (_mthd: Delay   , x: unit-> _                                              , _          ) = async.Delay x    : Async<'T>
    static member        Delay (_mthd: Delay   , x: unit-> Task<_>                                        , _          ) = x () : Task<'T>
    static member        Delay (_mthd: Delay   , x: unit-> Lazy<_>                                        , _          ) = lazy (x().Value) : Lazy<'T>
        
    static member inline Invoke (source : unit -> '``Monad<'T>``) : '``Monad<'T>`` =
        let inline call (mthd: ^M, input: unit -> ^I) = ((^M or ^I) : (static member Delay : _*_*_ -> _) mthd, input, Unchecked.defaultof<Delay>)
        call (Unchecked.defaultof<Delay>, source)
    
    // #else
    // static member inline Invoke (source : unit -> '``Monad<'T>``) : '``Monad<'T>`` = Bind.Invoke (Return.Invoke ()) source
    

    static member        Delay (_mthd: Delay   , x: unit-> ValueTask<_>                                   , _          ) = x () : ValueTask<'T>


[<System.ComponentModel.EditorBrowsable(System.ComponentModel.EditorBrowsableState.Never)>]
module TryBlock =
    type True  = True
    type False = False
    type While = While

    let [<Literal>]MessageTryWith = "Method TryWith not implemented. If the computation type is not lazy use a strict monad computation expression by adding .strict, otherwise it should have a static member TryWith."
    let [<Literal>]CodeTryWith = 10708

    let [<Literal>]MessageTryFinally = "Method TryFinally not implemented. If the computation type is not lazy use a strict monad computation expression by adding .strict, otherwise it should have a static member TryFinally."
    let [<Literal>]CodeTryFinally = 10709

    let [<Literal>]MessageWhile = "This monad doesn't seem to be lazy or at least it doesn't have a try-with method implemented, so using a while loop can lead to runtime errors. Make sure this type is lazy, otherwise use a strict monad by adding .strict"
    let [<Literal>]CodeWhile = 10710

open TryBlock

type TryWith =
    inherit Default1

    [<CompilerMessage(MessageWhile  , CodeWhile  , IsError = false)>]
    static member        TryWith (_: unit -> '``Monad<'T>`` when '``Monad<'T>`` : not struct, _: exn -> '``Monad<'T>``, _: Default4, _defaults: While) = raise Internals.Errors.exnUnreachable
    
    [<CompilerMessage(MessageWhile  , CodeWhile  , IsError = false)>]
    static member        TryWith (_: unit -> '``Monad<'T>`` when '``Monad<'T>`` :     struct, _: exn -> '``Monad<'T>``, _: Default3, _defaults: While) = raise Internals.Errors.exnUnreachable
    
    [<CompilerMessage(MessageTryWith, CodeTryWith, IsError = true)>]
    static member        TryWith (_: unit -> '``Monad<'T>`` when '``Monad<'T>`` : not struct, _: exn -> '``Monad<'T>``, _: Default4, _defaults: False) = raise Internals.Errors.exnUnreachable
    
    [<CompilerMessage(MessageTryWith, CodeTryWith, IsError = true)>]
    static member        TryWith (_: unit -> '``Monad<'T>`` when '``Monad<'T>`` :     struct, _: exn -> '``Monad<'T>``, _: Default3, _defaults: False) = raise Internals.Errors.exnUnreachable

    static member        TryWith (computation: unit -> '``Monad<'T>`` when '``Monad<'T>`` : not struct, catchHandler: exn -> '``Monad<'T>``, _: Default4, _defaults: True) = try computation () with e -> catchHandler e
    static member        TryWith (computation: unit -> '``Monad<'T>`` when '``Monad<'T>`` :     struct, catchHandler: exn -> '``Monad<'T>``, _: Default3, _defaults: True) = try computation () with e -> catchHandler e

    static member inline TryWith (computation: unit -> '``Monad<'T>``, catchHandler: exn -> '``Monad<'T>``, _: Default1, _) = (^``Monad<'T>`` : (static member TryWith : _*_->_) computation (), catchHandler) : '``Monad<'T>``
    static member inline TryWith (_: unit -> ^t when ^t: null and ^t: struct, _    : exn -> 't            , _: Default1, _) = ()
    
    static member        TryWith (computation: unit -> seq<_>        , catchHandler: exn -> seq<_>        , _: Default2, _) = seq (try (Seq.toArray (computation ())) with e -> Seq.toArray (catchHandler e))
    static member        TryWith (computation: unit -> 'R -> _       , catchHandler: exn -> 'R -> _       , _: Default2, _) = (fun s -> try (computation ()) s with e -> catchHandler e s) : 'R ->_
    static member        TryWith (computation: unit -> Async<_>      , catchHandler: exn -> Async<_>      , _: TryWith , _) = async.TryWith ((computation ()), catchHandler)
    static member        TryWith (computation: unit -> Task<_>       , catchHandler: exn -> Task<_>       , _: TryWith, True) = Task.tryWith catchHandler computation
    static member        TryWith (computation: unit -> ValueTask<_>  , catchHandler: exn -> ValueTask<_>  , _: TryWith, True) = ValueTask.tryWith catchHandler computation
    static member        TryWith (computation: unit -> Lazy<_>       , catchHandler: exn -> Lazy<_>       , _: TryWith , _) = lazy (try (computation ()).Force () with e -> (catchHandler e).Force ()) : Lazy<_>

    static member inline Invoke (source: '``Monad<'T>``) (f: exn -> '``Monad<'T>``) : '``Monad<'T>`` =
        let inline call (mthd: 'M, input: unit -> 'I, _output: 'R, h: exn -> 'I) = ((^M or ^I) : (static member TryWith : _*(exn -> _)*_*_ -> _) input, h, mthd, False)
        call (Unchecked.defaultof<TryWith>, (fun () -> source), Unchecked.defaultof<'``Monad<'T>``>, f)

    static member inline InvokeForStrict (source: unit ->'``Monad<'T>``) (f: exn -> '``Monad<'T>``) : '``Monad<'T>`` =
        let inline call (mthd: 'M, input: unit -> 'I, _output: 'R, h: exn -> 'I) = ((^M or ^I) : (static member TryWith : _*(exn -> _)*_*_ -> _) input, h, mthd, True)
        call (Unchecked.defaultof<TryWith>, source, Unchecked.defaultof<'``Monad<'T>``>, f)

    static member inline InvokeForWhile (source: '``Monad<'T>``) (f: exn -> '``Monad<'T>``) : '``Monad<'T>`` =
        let inline call (mthd: 'M, input: unit -> 'I, _output: 'R, h: exn -> 'I) = ((^M or ^I) : (static member TryWith : _*(exn -> _)*_*_ -> _) input, h, mthd, While)
        call (Unchecked.defaultof<TryWith>, (fun () -> source), Unchecked.defaultof<'``Monad<'T>``>, f)


type TryFinally =
    inherit Default1

    static member        TryFinally ((computation: unit -> seq<_>        , compensation: unit -> unit), _: Default2, _, _) = seq { try for e in computation () do yield e finally compensation () }

    [<CompilerMessage(MessageTryFinally, CodeTryFinally, IsError = true)>]
    static member        TryFinally ((_:           unit -> 'R -> _            , _: unit -> unit), _: Default2  , _, _defaults: False) = raise Internals.Errors.exnUnreachable
    static member        TryFinally ((computation: unit -> 'R -> _ , compensation: unit -> unit), _: Default2  , _, _defaults: True ) = fun s -> try computation () s finally compensation ()
    
    static member        TryFinally ((computation: unit -> Id<_>   , compensation: unit -> unit), _: TryFinally, _, _) = try computation () finally compensation ()
    static member        TryFinally ((computation: unit -> Async<_>, compensation: unit -> unit), _: TryFinally, _, _) = async.TryFinally (computation (), compensation) : Async<_>
    static member        TryFinally ((computation: unit -> Task<_>     , compensation: unit -> unit), _: TryFinally, _, True) = Task.tryFinally compensation computation : Task<_>
    static member        TryFinally ((computation: unit -> ValueTask<_>, compensation: unit -> unit), _: TryFinally, _, True) = ValueTask.tryFinally compensation computation : ValueTask<_>
    static member        TryFinally ((computation: unit -> Lazy<_> , compensation: unit -> unit), _: TryFinally, _, _) = lazy (try (computation ()).Force () finally compensation ()) : Lazy<_>

    static member inline Invoke (source: '``Monad<'T>``) (f: unit -> unit) : '``Monad<'T>`` =
        let inline call (mthd: 'M, input: unit ->'I, _output: 'I, h: unit -> unit) = ((^M or ^I) : (static member TryFinally : (_*_)*_*_*_ -> _) (input, h), mthd, Unchecked.defaultof<TryFinally>, False)
        call (Unchecked.defaultof<TryFinally>, (fun () -> source), Unchecked.defaultof<'``Monad<'T>``>, f)

    static member inline InvokeForStrict (source: unit ->'``Monad<'T>``) (f: unit -> unit) : '``Monad<'T>`` =
        let inline call (mthd: 'M, input: unit ->'I, _output: 'I, h: unit -> unit) = ((^M or ^I) : (static member TryFinally : (_*_)*_*_*_ -> _) (input, h), mthd, Unchecked.defaultof<TryFinally>, True)
        call (Unchecked.defaultof<TryFinally>, source, Unchecked.defaultof<'``Monad<'T>``>, f)

    static member inline InvokeOnInstance (source: '``Monad<'T>``) (f: unit -> unit) : '``Monad<'T>`` = (^``Monad<'T>`` : (static member TryFinally : _*_->_) source, f) : '``Monad<'T>``

type TryFinally with

    [<CompilerMessage(MessageTryFinally, CodeTryFinally, IsError = true)>]
    static member        TryFinally ((_: unit -> '``Monad<'T>`` when '``Monad<'T>`` :     struct, _: unit -> unit), _: Default3, _: Default2, _defaults: False) = raise Internals.Errors.exnUnreachable

    [<CompilerMessage(MessageTryFinally, CodeTryFinally, IsError = true)>]
    static member        TryFinally ((_: unit -> '``Monad<'T>`` when '``Monad<'T>`` : not struct, _: unit -> unit), _: Default3, _: Default1, _defaults: False) = raise Internals.Errors.exnUnreachable

    static member        TryFinally ((computation: unit -> '``Monad<'T>`` when '``Monad<'T>`` :     struct, compensation: unit -> unit), _: Default3, _: Default2, _defaults: True) = try computation () finally compensation ()
    static member        TryFinally ((computation: unit -> '``Monad<'T>`` when '``Monad<'T>`` : not struct, compensation: unit -> unit), _: Default3, _: Default1, _defaults: True) = try computation () finally compensation ()
    
    static member inline TryFinally ((computation: unit -> '``Monad<'T>``                                 , compensation: unit -> unit), _: Default1, _: TryFinally, _) = TryFinally.InvokeOnInstance (computation ()) compensation: '``Monad<'T>``
    static member inline TryFinally (( _         : unit -> ^t when ^t:null and ^t:struct                  , _           : unit -> unit), _: Default1, _            , _) = ()


type Using =
    inherit Default1
    
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> seq<'U>        , _: Using) = seq { try for e in body resource do yield e finally if not (isNull (box resource)) then resource.Dispose () } : seq<'U>
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> 'R -> 'U , _: Using   ) = (fun s -> try body resource s finally if not (isNull (box resource)) then resource.Dispose ()) : 'R->'U
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> Async<'U>, _: Using   ) = async.Using (resource, body)
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> Task<'U>     , _: Using) = Task.using resource body
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> ValueTask<'U>, _: Using) = ValueTask.using resource body
    static member        Using (resource: 'T when 'T :> IDisposable, body: 'T -> Lazy<'U> , _: Using   ) = lazy (try (body resource).Force () finally if not (isNull (box resource)) then resource.Dispose ()) : Lazy<'U>

    static member inline Invoke (source : 'T when 'T :> IDisposable) (f : 'T -> '``Monad<'U>``) : '``Monad<'U>`` =
        let inline call (mthd: 'M, input: 'T, _output: 'R, h: 'T -> 'I) = ((^M or ^I) : (static member Using : _*_*_ -> _) input, h, mthd)
        call (Unchecked.defaultof<Using>, source, Unchecked.defaultof<'``Monad<'U>``>, f)

    static member inline InvokeOnInstance (resource: 'T when 'T :> IDisposable) (body: 'T -> '``Monad<'U>``) : '``Monad<'U>`` =
        (^``Monad<'U>`` : (static member Using : _*_->_) resource, body) : '``Monad<'U>``

type Using with
    static member inline Using (resource: 'T when 'T :> IDisposable, body: 'T -> '``Monad<'U>`` when '``Monad<'U>``:     struct , _: Default3) = using resource body
    static member inline Using (resource: 'T when 'T :> IDisposable, body: 'T -> '``Monad<'U>`` when '``Monad<'U>``: not struct , _: Default2) = using resource body
    static member inline Using (resource: 'T when 'T :> IDisposable, body: 'T -> '``Monad<'U>``                                 , _: Default1) = TryFinally.InvokeOnInstance (body resource) (fun () -> if not (isNull (box resource)) then resource.Dispose ()) : '``Monad<'U>``
    static member inline Using (resource: 'T when 'T :> IDisposable, body: 'T -> '``Monad<'U>``                                 , _: Using   ) = Using.InvokeOnInstance resource body : '``Monad<'U>``
    static member inline Using (_                                  , _   : 'a -> ^t when ^t : null and ^t: struct               , _: Using   ) = ()

