namespace FSharpPlus.Control

#if !FABLE_COMPILER

open FSharpPlus


// MonadTrans

type Lift = static member inline Invoke (x: '``Monad<'T>``) = (^``MonadTrans<'Monad<'T>>`` : (static member Lift : _ -> ^``MonadTrans<'Monad<'T>>``) x)


// MonadAsync

type LiftAsync =
    static member inline Invoke (x: Async<'T>) : '``MonadAsync<'T>`` =
        let inline call_2 (_: ^a, b: ^b) = ((^a or ^b) : (static member LiftAsync : _ -> _) b)
        let inline call (a: 'a) = fun (x: 'x) -> call_2 (a, Unchecked.defaultof<'r>) x : 'r
        call Unchecked.defaultof<LiftAsync> x

    static member inline LiftAsync (_: 'R) = fun (x: Async<'T>) -> (^R : (static member LiftAsync : _ -> ^R) x)
    static member inline LiftAsync (_: ^t when ^t: null and ^t: struct) = ()
    static member        LiftAsync (_: Async<'T>) = fun (x: Async<'T>) -> x


// MonadError<'E, 'T> is a Monad<'T> with following operations

type Throw =
    static member inline Invoke (x: 'E) : '``'MonadError<'E,'T>`` =
        let inline call_2 (_: ^a, b: ^R, x) = ((^a or ^R) : (static member Throw : _*_->'R) (b, x))
        let inline call (a: 'a, x: 'x) = call_2 (a, Unchecked.defaultof<'r>, x) : 'r
        call (Unchecked.defaultof<Throw>, x)

    static member inline Throw (_: 'R, x: 'E) = (^R : (static member Throw : _ -> ^R) x)
    static member inline Throw (_: ^t when ^t: null and ^t: struct, _) = id
    static member        Throw (_: Result<'T,'E>, x: 'E) = Error x     : Result<'T,'E>
    static member        Throw (_: Choice<'T,'E>, x: 'E) = Choice2Of2 x: Choice<'T,'E>

type Catch =
    static member        Catch (x: Result<'a,'e1>, k: 'e1->Result<'a,'e2>) = Result.bindError k x
    static member        Catch (x: Choice<'a,'e1>, k: 'e1->Choice<'a,'e2>) = Choice.bindChoice2Of2 k x

    static member inline Invoke (x: '``MonadError<'E1,'T>``) (f: 'E1->'``MonadError<'E2,'T>``) : '``MonadError<'E2,'T>`` =
        let inline call_3 (_: ^a, b: ^b, _: ^c, f: ^f) = ((^a or ^b or ^c) : (static member Catch : _*_ -> _) b, f)
        call_3 (Unchecked.defaultof<Catch>, x, Unchecked.defaultof<'``MonadError<'E2,'T>``>, f)


// MonadCont<'C, 'T> is a Monad<'T> with following operations

type CallCC = static member inline Invoke (f: (('T -> '``MonadCont<'U>``) ->'``MonadCont<'T>``)) = (^``MonadCont<'T>`` : (static member CallCC : _ -> '``MonadCont<'T>``) f)


// MonadState<'S, 'T> is a Monad<'T> with following operations

type Get = static member inline Invoke ()      : '``MonadState<'S, 'S>``   = (^``MonadState<'S, 'S>``   : (static member Get :      _) ())
type Put = static member inline Invoke (x: 'S) : '``MonadState<'S, unit>`` = (^``MonadState<'S, unit>`` : (static member Put : _ -> _) x)


// MonadReader<'R, 'T> is a Monad<'T> with following operations

type Ask   = static member inline Invoke ()                                             : '``MonadReader<'R, 'T>``  = (^``MonadReader<'R, 'T>``  : (static member Ask   : _) ())
type Local = static member inline Invoke (f: 'R1 -> 'R2) (m: ^``MonadReader<'R2, 'T>``) : '``MonadReader<'R1, 'T>`` = (^``MonadReader<'R1, 'T>`` : (static member Local : _*_ -> _) m, f)


// MonadWriter<'Monoid, 'T> is a Monad<'T> with following operations
    
type Tell   = static member inline Invoke (w: 'Monoid)                                               : '``MonadWriter<'Monoid,unit>``           = (^``MonadWriter<'Monoid,unit>``           : (static member Tell   : _ -> _) w)
type Listen = static member inline Invoke (m: '``MonadWriter<'Monoid,'T>``)                          : '``MonadWriter<'Monoid,('T * 'Monoid)>`` = (^``MonadWriter<'Monoid,('T * 'Monoid)>`` : (static member Listen : _ -> _) m)
type Pass   = static member inline Invoke (m: '``MonadWriter<'Monoid,('T * ('Monoid -> 'Monoid))>``) : '``MonadWriter<'Monoid,'T>``             = (^``MonadWriter<'Monoid,'T>``             : (static member Pass   : _ -> _) m)

#endif


// Multilayered monads

open FSharpPlus.Control

type BindInto =
    static member inline BindInto (source: option<'T> , [<InlineIfLambda>]binder: 'T -> '``Monad<option<'U>>``)  : _ -> '``Monad<option<'U>>``  = fun (result: 'U option -> _) -> source |> Option.either binder (fun () -> result None)
    static member inline BindInto (source: voption<'T>, [<InlineIfLambda>]binder: 'T -> '``Monad<voption<'U>>``) : _ -> '``Monad<voption<'U>>`` = fun (result: 'U voption -> _) -> source |> ValueOption.either binder (fun () -> result ValueNone)
    static member inline BindInto (source: Result<'T, 'Error>, [<InlineIfLambda>]binder: 'T -> '``Monad<Result<'U, 'Error>>``)  : _ -> '``Monad<Result<'U, 'Error>>`` = fun (result: Result<'U, 'Error> -> _) -> source |> Result.either binder (Error >> result)
    static member inline BindInto (source: Choice<'T, 'Error>, [<InlineIfLambda>]binder: 'T -> '``Monad<Choice<'U, 'Error>>``)  : _ -> '``Monad<Choice<'U, 'Error>>`` = fun (result: Choice<'U, 'Error> -> _) -> source |> Choice.either binder (Choice2Of2 >> result)
    static member inline BindInto (source: List<'T>, [<InlineIfLambda>]binder: 'T -> '``Monad<List<'U>>``) : _ -> '``Monad<List<'U>>`` = fun (result: List<'U> -> _) ->  List.foldBack (fun x xs -> Bind.Invoke x (fun x' -> Bind.Invoke xs (fun xs' -> result (x' @ xs')))) (List.map binder source) (result [])
    static member inline BindInto (source: 'T []   , [<InlineIfLambda>]binder: 'T -> '``Monad<'U []>``)    : _ -> '``Monad<'U []>``    = fun (result: 'U [] -> _) -> Array.foldBack (fun x xs -> Bind.Invoke x (fun x' -> Bind.Invoke xs (fun xs' -> result (Array.append x' xs')))) (Array.map binder source) (result [||])

    static member inline Invoke result (binder: 'T -> '``Monad<'U>``) (source: '``Monad<'T>``) : '``Monad<'U>`` =
        let inline call_2 (_: ^a, b: ^b, _: ^c, f: ^f) = ((^a or ^b or ^c) : (static member BindInto : _*_ -> _) b, f)
        call_2 (Unchecked.defaultof<BindInto>, source, Unchecked.defaultof<'``Monad<'U>``>, binder) result
