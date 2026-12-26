namespace FSharpPlus

open System
//open FSharpPlus.Control

#nowarn "0077" // Member constraints with the name 'set_Item' ...

/// Generic functions and operators
[<AutoOpenAttribute>]
module Operators =

    open FSharpPlus.Internals.Errors

    // Common combinators

    /// <summary>Creates a new function with first two arguments flipped.</summary>
    /// <category index="0">Common Combinators</category>
    let inline flip f (x: 'T) (y: 'V) : 'Result = f y x
    
    /// <summary> Creates a constant function.</summary>
    /// <param name="k">The constant value.</param>
    /// <returns>The constant value function.</returns>
    /// <category index="0">Common Combinators</category>
    let inline konst (k: 'T) = fun (_: 'Ignored) -> k

    /// <summary>Takes a function expecting a tuple of two elements and returns a function expecting two curried arguments.</summary>
    /// <category index="0">Common Combinators</category>
    let inline curry f (x: 'T1) (y: 'T2) : 'Result = f (x, y)
    
    /// <summary>
    /// Takes a function expecting two curried arguments and returns a function expecting a tuple of two elements. Same as (&lt;||).
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline uncurry f (x: 'T1, y: 'T2) : 'Result = f x y
    
    (*
    #if !FABLE_COMPILER
    /// <summary>
    /// Takes a function expecting a tuple of any N number of elements and returns a function expecting N curried arguments.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline curryN (f: (^``T1 * ^T2 * ... * ^Tn``) -> 'Result) : 'T1 -> '``T2 -> ... -> 'Tn -> 'Result`` = fun t -> Curry.Invoke f t
    
    /// <summary>
    /// Takes a function expecting any N number of curried arguments and returns a function expecting a tuple of N elements.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline uncurryN (f: 'T1 -> '``T2 -> ... -> 'Tn -> 'Result``) (t: (^``T1 * ^T2 * ... * ^Tn``)) = Uncurry.Invoke f t : 'Result
    #endif
    *)

    /// <summary>
    /// Turn a function into something that looks like an operator. See <a href="../operators-common.html#Functions-as-operators">Functions as operators</a>.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline (</) x = (|>) x

    /// <summary>
    /// Turn a function into something that looks like an operator. See <a href="../operators-common.html#Functions-as-operators">Functions as operators</a>.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline (/>) x = flip x
    
    /// <summary>
    /// Executes a side-effect function and returns the original input value. Same as 'tap' but with arguments flipped.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline (|-) source ([<InlineIfLambda>]f: 'T -> unit) = f source; source

    /// <summary>
    /// Executes a side-effect function and returns the original input value.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let tap (f: 'T -> unit) x = f x; x

    /// <summary>Extracts a value from either side of a Result.</summary>
    /// <category index="0">Common Combinators</category>
    /// <param name="fOk">Function to be applied to source, if it contains an Ok value.</param>
    /// <param name="fError">Function to be applied to source, if it contains an Error value.</param>
    /// <param name="source">The source value, containing an Ok or an Error.</param>
    /// <returns>The result of applying either functions.</returns>
    let inline either fOk fError (source: Result<'T,'Error>) : 'U = match source with Ok x -> fOk x | Error x -> fError x

    /// <summary>
    /// Takes a function, a default value and a option value. If the option value is None, the function returns the default value.
    /// Otherwise, it applies the function to the value inside Some and returns the result.
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline option f n = function Some x -> f x | None -> n

    /// <summary>
    /// Tuple two arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple2<'T1, 'T2> (t1: 'T1) (t2: 'T2) = t1, t2

    /// <summary>
    /// Tuple three arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple3<'T1, 'T2, 'T3> (t1: 'T1) (t2: 'T2) (t3: 'T3) = t1, t2, t3

    /// <summary>
    /// Tuple four arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple4<'T1, 'T2, 'T3, 'T4> (t1: 'T1) (t2: 'T2) (t3: 'T3) (t4: 'T4) = t1, t2, t3, t4

    /// <summary>
    /// Tuple five arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple5<'T1, 'T2, 'T3, 'T4, 'T5> (t1: 'T1) (t2: 'T2) (t3: 'T3) (t4: 'T4) (t5: 'T5) = t1, t2, t3, t4, t5

    /// Tuple six arguments
    /// <category index="0">Common Combinators</category>
    let inline tuple6<'T1, 'T2, 'T3, 'T4, 'T5, 'T6> (t1: 'T1) (t2: 'T2) (t3: 'T3) (t4: 'T4) (t5: 'T5) (t6: 'T6) = t1, t2, t3, t4, t5, t6

    /// <summary>
    /// Tuple seven arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple7<'T1, 'T2, 'T3, 'T4, 'T5, 'T6, 'T7> (t1: 'T1) (t2: 'T2) (t3: 'T3) (t4: 'T4) (t5: 'T5) (t6: 'T6) (t7: 'T7) = t1, t2, t3, t4, t5, t6, t7

    /// <summary>
    /// Tuple eight arguments
    /// </summary>
    /// <category index="0">Common Combinators</category>
    let inline tuple8<'T1, 'T2, 'T3, 'T4, 'T5, 'T6, 'T7, 'T8> (t1: 'T1) (t2: 'T2) (t3: 'T3) (t4: 'T4) (t5: 'T5) (t6: 'T6) (t7: 'T7) (t8: 'T8) = t1, t2, t3, t4, t5, t6, t7, t8
         


    // Functor ----------------------------------------------------------------


    (*

    /// <summary>
    /// Lifts a function into two Functors.
    /// To be used in pipe-forward style expressions
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (|>>>) (x: '``Functor1<Functor2<'T>>``) (f: 'T -> 'U) : '``Functor1<Functor2<'U>>`` =
        (Map.Invoke >> (Map.Invoke: ('``Functor2<'T>`` -> '``Functor2<'U>``) -> _)) f x

    /// <summary>
    /// Lifts a function into two Functors.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (<<<|) (f: 'T -> 'U) (x: '``Functor1<Functor2<'T>>``) : '``Functor1<Functor2<'U>`` =
        (Map.Invoke >> (Map.Invoke: ('``Functor2<'T>`` -> '``Functor2<'U>``) -> _)) f x

    /// <summary>
    /// Like map but ignoring the results.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline iter (action: 'T->unit) (source: '``Functor<'T>``) : unit = Iterate.Invoke action source

    /// <summary>
    /// Replaces a functor value with the supplied one, ignoring the original value.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (|!>) (source: '``Functor<'T>``) (value: 'U) : '``Functor<'U>`` = Map.Invoke (fun _ -> value) source
    
    /// <summary>
    /// Replaces a functor value with the supplied one, ignoring the original value.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline (<!|) (value: 'U) (source: '``Functor<'T>``) : '``Functor<'U>`` = Map.Invoke (fun _ -> value) source
    
    /// <summary>
    /// Un-zips (un-tuple) two functors.
    /// </summary>
    /// <category index="1">Functor</category>
    let inline unzip (source: '``Functor<'T1 * 'T2>``) = Unzip.Invoke source : '``Functor<'T1>`` * '``Functor<'T2>``

    /// <summary>
    /// Zips (tuple) two functors.
    /// </summary>
    /// <remarks>
    /// For collections, if one collection is shorter, excess elements are discarded from the right end of the longer collection. 
    /// </remarks>
    /// <category index="1">Functor</category>
    let inline zip (source1: '``ZipFunctor<'T1>``) (source2: '``ZipFunctor<'T2>``) : '``ZipFunctor<'T1 * 'T2>`` = Zip.Invoke source1 source2

    /// <summary>
    /// Zips (tuple) three functors.
    /// </summary>
    /// <remarks>
    /// For collections, if one collection is shorter, excess elements are discarded from the right end of the longer collection.
    /// </remarks>
    /// <category index="1">Functor</category>
    let inline zip3 (source1: '``ZipFunctor<'T1>``) (source2: '``ZipFunctor<'T2>``) (source3: '``ZipFunctor<'T3>``) : '``ZipFunctor<'T1 * 'T2 * 'T3>`` = Zip3.Invoke source1 source2 source3

    // Applicative ------------------------------------------------------------
    


    /// <summary>
    /// Applies 2 lifted arguments to a non-lifted function. Equivalent to map2 in non list-like types.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline lift2 (f: 'T->'U->'V) (x: '``Applicative<'T>``) (y: '``Applicative<'U>``) : '``Applicative<'V>`` = Lift2.Invoke f x y

    /// <summary>
    /// Applies 3 lifted arguments to a non-lifted function. Equivalent to map3 in non list-like types.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline lift3 (f: 'T->'U->'V->'W) (x: '``Applicative<'T>``) (y: '``Applicative<'U>``) (z: '``Applicative<'V>``) : '``Applicative<'W>`` = Lift3.Invoke f x y z

    /// <summary>
    /// Sequences two applicatives left-to-right, discarding the value of the first argument.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline ( *>) (x: '``Applicative<'T>``) (y: '``Applicative<'U>``) : '``Applicative<'U>`` = ((fun (_: 'T) (k: 'U) -> k) <!>  x : '``Applicative<'U->'U>``) <*> y
    
    /// <summary>
    /// Sequences two applicatives left-to-right, discarding the value of the second argument.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<*  ) (x: '``Applicative<'U>``) (y: '``Applicative<'T>``) : '``Applicative<'U>`` = ((fun (k: 'U) (_: 'T) -> k ) <!> x : '``Applicative<'T->'U>``) <*> y

    /// <summary>
    /// Transforms an alternative value (which has the notion of success/failure) to an alternative
    /// that always succeed, wrapping the original value into an option to signify success/failure of the original alternative.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline opt (v: '``Alternative<'T>``) : '``Alternative<option<'T>>`` = (Some : 'T -> _) <!> v </Append.Invoke/> result (None: option<'T>)


    /// <summary>
    /// Lifts a value into a ZipFunctor. Same as return in (zip) Computation Expressions.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline pur (x: 'T) : '``ZipFunctor<'T>`` = Pure.Invoke x

    /// <summary>
    /// Apply a lifted argument to a lifted function: f &lt;/&gt; arg.
    /// Same as &lt;*&gt; but for non sequential applicatives.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<.>) (f: '``ZipApplicative<'T -> 'U>``) (x: '``ZipApplicative<'T>``) : '``ZipApplicative<'U>`` = ZipApply.Invoke f x : '``ZipApplicative<'U>``

    /// <summary>
    /// Applies 2 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline map2 (f: 'T->'U->'V) (x: '``ZipApplicative<'T>``) (y: '``ZipApplicative<'U>``) : '``ZipApplicative<'V>`` = Map2.Invoke f x y

    /// <summary>
    /// Applies 3 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline map3 (f: 'T->'U->'V->'W) (x: '``ZipApplicative<'T>``) (y: '``ZipApplicative<'U>``) (z: '``ZipApplicative<'V>``) : '``ZipApplicative<'W>`` = Map3.Invoke f x y z

    /// <summary>
    /// Applies two applicatives left-to-right in a non-sequential way, discarding the value of the first argument.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (.>) (x: '``ZipApplicative<'T>``) (y: '``ZipApplicative<'U>``) : '``ZipApplicative<'U>`` = ((fun (_: 'T) (k: 'U) -> k) <!>  x : '``ZipApplicative<'U->'U>``) <.> y
    
    /// <summary>
    /// Applies two applicatives left-to-right in a non-sequential way, discarding the value of the second argument.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<.) (x: '``ZipApplicative<'U>``) (y: '``ZipApplicative<'T>``) : '``ZipApplicative<'U>`` = ((fun (k: 'U) (_: 'T) -> k ) <!> x : '``ZipApplicative<'T->'U>``) <.> y

    /// <summary>
    /// Applies 2 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// Operator version of 'map2'.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<<||) (f: 'T->'U->'V) (x: '``ZipApplicative<'T>``, y: '``ZipApplicative<'U>``) : '``ZipApplicative<'V>`` = Map2.Invoke f x y

    /// <summary>
    /// Applies 2 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// Operator version of 'map2' but with arguments flipped.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (||>>) (x: '``ZipApplicative<'T>``, y: '``ZipApplicative<'U>``) (f: 'T->'U->'V) : '``ZipApplicative<'V>`` = Map2.Invoke f x y

    /// <summary>
    /// Applies 3 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// Operator version of 'map3'.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (<<|||) (f: 'T->'U->'V->'W) (x: '``ZipApplicative<'T>``, y: '``ZipApplicative<'U>``, z: '``ZipApplicative<'V>``) : '``ZipApplicative<'W>`` = Map3.Invoke f x y z

    /// <summary>
    /// Applies 3 lifted arguments to a non-lifted function with pointwise and/or parallel semantics.
    /// Operator version of 'map3' but with arguments flipped.
    /// </summary>
    /// <category index="2">Applicative</category>
    let inline (|||>>) (x: '``ZipApplicative<'T>``, y: '``ZipApplicative<'U>``, z: '``ZipApplicative<'V>``) (f: 'T->'U->'V->'W) : '``ZipApplicative<'W>`` = Map3.Invoke f x y z



    // Monad -----------------------------------------------------------
    


    /// <summary>
    /// Flattens two layers of monadic information into one.
    /// </summary>
    /// <category index="3">Monad</category>
    let inline join (x: '``Monad<Monad<'T>>``) : '``Monad<'T>`` = Join.Invoke x
    
    *)

    // Monoid -----------------------------------------------------------------

    /// <summary>
    /// Gets a value that represents the 0 element of a Monoid.
    /// </summary>
    /// <category index="4">Monoid</category>
    let inline getZero () : 'Monoid = Zero.Invoke ()

    /// <summary>
    /// A value that represents the 0 element of a Monoid.
    /// </summary>
    /// <category index="4">Monoid</category>
    let inline zero< .. > : ^Monoid = Zero.Invoke ()
    
    /// <summary>
    /// Combines two monoids in one.
    /// </summary>
    /// <category index="4">Monoid</category>
    let inline (++) (x: 'Monoid) (y: 'Monoid) : 'Monoid = Plus.Invoke x y

    /// <summary>
    /// Combines two monoids in one.
    /// </summary>
    /// <category index="4">Monoid</category>
    let inline plus (x: 'Monoid) (y: 'Monoid) : 'Monoid = Plus.Invoke x y

    (*
    module Seq =
        /// <summary>
        /// Folds all values in the sequence using the monoidal addition.
        /// </summary>
        /// <category index="4">Monoid</category>
        let inline sum< ^Monoid when (Sum or seq< ^Monoid> or ^Monoid) : (static member Sum: seq<'Monoid> * 'Monoid * Sum -> 'Monoid)> (x: seq<'Monoid>) : 'Monoid = Sum.Invoke x


    // Alternative/Monadplus/Arrowplus ----------------------------------------

    /// <summary>
    /// Gets a functor representing the empty value.
    /// </summary>
    /// <category index="5">Alternative/Monadplus/Arrowplus</category>
    let inline getEmpty () : '``Functor<'T>`` = Empty.Invoke ()

    /// <summary>
    /// A functor representing the empty value.
    /// </summary>
    /// <category index="5">Alternative/Monadplus/Arrowplus</category>
    [<GeneralizableValue>]
    let inline empty< ^``Functor<'T>`` when (Empty or ^``Functor<'T>``) : (static member Empty : ^``Functor<'T>`` * Empty -> ^``Functor<'T>``) > : ^``Functor<'T>`` = Empty.Invoke ()

    /// <summary>
    /// Combines two Alternatives
    /// </summary>
    /// <category index="5">Alternative/Monadplus/Arrowplus</category>
    let inline (<|>) (x: '``Functor<'T>``) (y: '``Functor<'T>``) : '``Functor<'T>`` = Append.Invoke x y

    /// <summary>
    /// Conditional failure of Alternative computations.
    /// If true it lifts the unit value, else it returns empty.
    ///
    /// Common uses of guard include conditionally signaling an error in an error monad and conditionally rejecting the current choice in an Alternative-based parser.
    /// </summary>
    /// <category index="5">Alternative/Monadplus/Arrowplus</category>
    let inline guard< ^``MonadPlus<unit>`` when (Return or ^``MonadPlus<unit>``) :
        (static member Return: ^``MonadPlus<unit>`` * Return -> (unit -> ^``MonadPlus<unit>``)) and
        (Empty or ^``MonadPlus<unit>``) : (static member Empty: ^``MonadPlus<unit>`` * Empty -> ^``MonadPlus<unit>``)> x : '``MonadPlus<unit>`` = if x then Return.Invoke () else Empty.Invoke ()

    
    // Contravariant/Bifunctor/Profunctor/Invariant ---------------------------

    /// <summary>
    /// Maps over the input.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline contramap (f: 'U->'T) (x: '``Contravariant<'T>``) : '``Contravariant<'U>`` = Contramap.Invoke f x

    /// <summary>
    /// Maps over both arguments of the Bifunctor at the same time.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline bimap (f: 'T->'U) (g: 'V->'W) (source: '``Bifunctor<'T,'V>``) : '``Bifunctor<'U,'W>`` = Bimap.Invoke f g source

    /// <summary>
    /// Maps covariantly over the first argument of the Bifunctor.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline first (f: 'T->'V) (source: '``Bifunctor<'T,'V>``) : '``Bifunctor<'U,'V>`` = MapFirst.Invoke f source

    /// <summary>
    /// Maps covariantly over the second argument of the Bifunctor.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline second (f: 'V->'W) (source: '``Bifunctor<'T,'V>``) : '``Bifunctor<'T,'W>`` = Map.Invoke f source

    /// <summary>
    /// Maps over both arguments at the same time of a Profunctor.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline dimap (f: 'A->'B) (g: 'C->'D) (source: '``Profunctor<'B,'C>``) : '``Profunctor<'A,'D>`` = Dimap.Invoke f g source

    /// <summary>
    /// Maps over the left part of a Profunctor.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline lmap (f: 'A->'B) (source: ^``Profunctor<'B,'C>``) : '``Profunctor<'A,'C>`` = Contramap.Invoke f source

    /// <summary>
    /// Maps over the right part of a Profunctor.
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline rmap (f: 'C->'D) (source: '``Profunctor<'B,'C>``) : '``Profunctor<'B,'D>`` = Map.Invoke f source

    #endif

    /// <summary>
    /// Maps a pair of functions over an Invariant Functor
    /// </summary>
    /// <category index="6">Contravariant/Bifunctor/Profunctor/Invariant</category>
    let inline invmap (f: 'T -> 'U) (g: 'U -> 'T) (source: '``InvariantFunctor<'T>``) = Invmap.Invoke f g source : '``InvariantFunctor<'U>``


    #if !FABLE_COMPILER


    
    
    // Comonads

    /// <summary>
    /// Extracts a value from a comonadic context.
    /// </summary>
    /// <category index="17">Comonads</category>
    let inline extract (x: '``Comonad<'T>``) : 'T = Extract.Invoke x

    /// <summary> Extends a local context-dependent computation to a global computation. </summary>
    /// <category index="17">Comonads</category>
    let inline extend (g: '``Comonad<'T>``->'U) (s: '``Comonad<'T>``) : '``Comonad<'U>`` = Extend.Invoke g s

    /// <summary> Extends a local context-dependent computation to a global computation.
    /// Same as <c>extend</c> but with flipped arguments. </summary>
    /// <category index="17">Comonads</category>
    let inline (=>>) (s: '``Comonad<'T>``) (g: '``Comonad<'T>``->'U) : '``Comonad<'U>`` = Extend.Invoke g s

    /// <summary>
    /// Duplicates a comonadic context.
    /// </summary>
    /// <category index="17">Comonads</category>
    let inline duplicate (x: '``Comonad<'T>``) : '``Comonad<'Comonad<'T>>`` = Duplicate.Invoke x

    

    
    // Collection

    /// <summary>
    /// Converts to a Collection from a list.
    /// </summary>
    /// <category index="19">Collection</category>
    let inline ofList (source: list<'T>) = OfList.Invoke source : '``Collection<'T>``

    /// <summary>
    /// Converts to a Collection from a seq.
    /// </summary>
    /// <category index="19">Collection</category>
    let inline ofSeq (source: seq<'T> ) = OfSeq.Invoke source : '``Collection<'T>``

    /// <summary>Returns a new collection containing only the elements of the collection
    /// for which the given predicate returns "true"</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <param name="predicate">The function to test the input elements.</param>
    /// <param name="source">The input collection.</param>
    /// <returns>A collection containing only the elements that satisfy the predicate.</returns>
    let inline filter (predicate: 'T -> bool) (source: '``Collection<'T>``) : '``Collection<'T>`` = Filter.Invoke predicate source

    /// <summary>Returns a collection that skips N elements of the original collection and then yields the
    /// remaining elements of the collection.</summary>
    /// <category index="19">Collection</category>
    /// <remarks>Throws <c>InvalidOperationException</c>
    /// when count exceeds the number of elements in the collection. <c>drop</c>
    /// returns an empty collection instead of throwing an exception.</remarks>
    /// <param name="count">The number of items to skip.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    /// <exception cref="System.InvalidOperationException">Thrown when count exceeds the number of elements
    /// in the collection.</exception>
    let inline skip (count: int) (source: '``Collection<'T>``) : '``Collection<'T>`` = Skip.Invoke count source

    /// <summary>Gets the first N elements of the collection.</summary>
    /// <category index="19">Collection</category>
    /// <remarks>Throws <c>InvalidOperationException</c>
    /// if the count exceeds the number of elements in the collection. <c>limit</c>
    /// returns as many items as the collection contains instead of throwing an exception.</remarks>
    ///
    /// <param name="count">The number of items to take.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the input collection is empty.</exception>
    /// <exception cref="System.InvalidOperationException">Thrown when count exceeds the number of elements
    /// in the collection.</exception>
    let inline take (count: int) (source: '``Collection<'T>``) : '``Collection<'T>`` = Take.Invoke count source

    /// <summary>Returns a collection that drops N elements of the original collection and then yields the
    /// remaining elements of the collection.</summary>
    /// <category index="19">Collection</category>
    /// <remarks>When count exceeds the number of elements in the collection it
    /// returns an empty collection instead of throwing an exception.</remarks>
    /// <param name="count">The number of items to drop.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    let inline drop (count: int) (source: '``Collection<'T>``) : '``Collection<'T>`` = Drop.Invoke count source

    /// <summary>Returns a collection with at most N elements.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="count">The maximum number of items to return.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input sequence is null.</exception>
    let inline limit (count: int) (source: '``Collection<'T>``) : '``Collection<'T>`` = Limit.Invoke count source

    /// <summary>Applies a key-generating function to each element of a collection and yields a collection of 
    /// unique keys. Each unique key contains a collection of all elements that match 
    /// to this key.</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <remarks>This function returns a collection that digests the whole initial collection as soon as 
    /// that collection is iterated. As a result this function should not be used with 
    /// large or infinite collections. The function makes no assumption on the ordering of the original 
    /// collection.</remarks>
    ///
    /// <param name="projection">A function that transforms an element of the collection into a comparable key.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    let inline groupBy (projection: 'T->'Key when 'Key : equality) (source: '``Collection<'T>``) : '``Collection<'Key * 'Collection<'T>>`` = GroupBy.Invoke projection source

    /// <summary>Applies a key-generating function to each element of a collection and yields a collection of 
    /// keys tupled with values. Each key contains a collection of all adjacent elements that match 
    /// to this key, therefore keys are not unique but they can't be adjacent
    /// as each time the key changes, a new group is yield.</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <remarks>The ordering of the original collection is respected.</remarks>
    ///
    /// <param name="projection">A function that transforms an element of the collection into a comparable key.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    let inline chunkBy (projection: 'T->'Key when 'Key : equality) (source: '``Collection<'T>``) : '``Collection<'Key * 'Collection<'T>>`` = ChunkBy.Invoke projection source

    /// <summary>Returns a collection that contains all elements of the original collection while the
    /// given predicate returns true, and then returns no further elements.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="predicate">A function that evaluates to false when no more items should be returned.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline takeWhile (predicate: 'T->bool) (source: '``Collection<'T>``) : '``Collection<'T>`` = TakeWhile.Invoke predicate source

    /// <summary>Bypasses elements in a collection while the given predicate returns true, and then returns
    /// the remaining elements of the collection.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="predicate">A function that evaluates to false when no more items should be skipped.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline skipWhile (predicate: 'T->bool) (source: '``Collection<'T>``) : '``Collection<'T>`` = SkipWhile.Invoke predicate source

    /// <summary>
    /// Generic 'choose' for any collection.
    /// 
    /// A combination of map and filter, `choose` enables you to transform
    /// and select elements at the same time.
    /// </summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="chooser">
    /// A function that is applied to each element in the
    /// collection and returns an option value. When the result is a Some then
    /// the unwrapped value is included in the result collection, otherwise
    /// it is discarded.
    /// </param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.InvalidOperationException">Thrown when the input collection is an Id.</exception>
    let inline choose (chooser: 'T->'U option) (source: '``Collection<'T>``) : '``Collection<'U>`` = Choose.Invoke chooser source

    /// <summary>Returns a collection that contains no duplicate entries according to generic hash and
    /// equality comparisons on the entries.
    /// If an element occurs multiple times in the collection then the later occurrences are discarded.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline distinct (source: '``Collection<'T> when 'T : equality``) : '``Collection<'T> when 'T : equality`` = Distinct.Invoke source

    /// <summary>Returns a collection that contains no duplicate entries according to the 
    /// generic hash and equality comparisons on the keys returned by the given key-generating function.
    /// If an element occurs multiple times in the collection then the later occurrences are discarded.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="projection">A function transforming the collection items into comparable keys.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline distinctBy (projection: 'T->'Key when 'Key : equality) (source: '``Collection<'T>``) : '``Collection<'T>`` = DistinctBy.Invoke projection source

    /// <summary>Inserts a separator between each element.</summary>
    /// <category index="19">Collection</category>
    let inline intersperse (sep: 'T) (source: '``Collection<'T>``) : '``Collection<'T>`` = Intersperse.Invoke sep source
    
    /// <summary>Replaces part of the collection with a new part</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="oldValue">A collection that if part of the source collection
    /// should be replaced with newValue.</param>
    /// <param name="newValue">The collection to replace oldValue with.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The resulting collection with oldValue replaced with newValue.</returns>
    let inline replace (oldValue: 'Collection) (newValue: 'Collection) (source: 'Collection) = Replace.Invoke oldValue newValue source : 'Collection

    /// <summary>Returns a new collection with the elements in reverse order.</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <param name="source">The input collection.</param>
    /// <returns>The reversed collection.</returns>
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline rev (source: '``Collection<'T>``) = Rev.Invoke source : '``Collection<'T>``

    /// <summary>Like fold, but computes on-demand and returns the collection of intermediary and final results.</summary>
    /// <category index="19">Collection</category>
    ///
    /// <param name="folder">A function that updates the state with each element from the collection.</param>
    /// <param name="state">The initial state.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The resulting collection of computed states.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline scan (folder: 'State->'T->'State) state (source: '``Collection<'T>``) = Scan.Invoke folder (state: 'State) source : '``Collection<'State>``

    /// <summary>Returns a collection ordered by keys.</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <remarks>This function makes no assumption on the ordering of the original collection.
    ///
    /// This is a stable sort, that is the original order of equal elements is preserved.</remarks>
    ///
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline sort (source: '``Collection<'T> when 'T : comparison``) : '``Collection<'T> when 'T : comparison`` = Sort.Invoke source

    /// <summary>Applies a key-generating function to each element of a collection and returns a collection ordered
    /// by keys. The keys are compared using generic comparison as implemented by <c>Operators.compare</c>.</summary> 
    /// <category index="19">Collection</category>
    /// 
    /// <remarks>This function makes no assumption on the ordering of the original collection.
    ///
    /// This is a stable sort, that is the original order of equal elements is preserved.</remarks>
    ///
    /// <param name="projection">A function to transform items of the input collection into comparable keys.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline sortBy (projection: 'T->'Key when 'Key : comparison) (source: '``Collection<'T>``) : '``Collection<'T>`` = SortBy.Invoke projection source

    /// <summary>Yields a collection ordered descending by keys.</summary>
    /// <category index="19">Collection</category>
    /// 
    /// <remarks>This function makes no assumption on the ordering of the original collection.
    ///
    /// This is a stable sort, that is the original order of equal elements is preserved.</remarks>
    ///
    /// <param name="projection">A function to transform items of the input collection into comparable keys.</param>
    /// <param name="source">The input collection.</param>
    ///
    /// <returns>The result collection.</returns>
    ///
    /// <exception cref="System.ArgumentNullException">Thrown when the input collection is null.</exception>
    let inline sortByDescending (projection: 'T->'Key when 'Key : comparison) (source: '``Collection<'T>``) : '``Collection<'T>`` = SortByDescending.Invoke projection source

    /// <summary>Splits a given ordered collection at each of the given sub-ordered collections</summary>
    /// <category index="19">Collection</category>
    ///
    /// <example>
    /// <code>
    /// > "asdf" |> split ["s"];;
    /// val it : string list = ["a"; "df"]
    ///
    /// > [1;2;3;4;5;6;7] |> split [ [2;3]; [5] ];;
    /// val it : int list list = [[1]; [4]; [6; 7]]
    /// </code>
    /// </example>
    let inline split (sep: '``'Collection<'OrderedCollection>``) (source: 'OrderedCollection) = Split.Invoke sep source : '``'Collection<'OrderedCollection>``

    #endif

    // Tuple
    
    /// <summary>
    /// Gets the value of the first component of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline item1 tuple = Item1.Invoke tuple

    /// <summary>
    /// Gets the value of the second component of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline item2 tuple = Item2.Invoke tuple

    /// <summary>
    /// Gets the value of the third component of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline item3 tuple = Item3.Invoke tuple

    /// <summary>
    /// Gets the value of the fourth component of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline item4 tuple = Item4.Invoke tuple

    /// <summary>
    /// Gets the value of the fifth component of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline item5 tuple = Item5.Invoke tuple

    /// <summary>
    /// Maps the first value of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline mapItem1 (mapping: 'T -> 'U) (tuple: '``('T * ..)``) = MapItem1.Invoke mapping tuple : '``('U * ..)``

    /// <summary>
    /// Maps the second value of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline mapItem2 (mapping: 'T -> 'U) (tuple: '``('A * 'T * ..)``) = MapItem2.Invoke mapping tuple : '``('A * 'U * ..)``

    /// <summary>
    /// Maps the third value of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline mapItem3 (mapping: 'T -> 'U) (tuple: '``('A * 'B * 'T * ..)``) = MapItem3.Invoke mapping tuple : '``('A * 'B * 'U * ..)``

    /// <summary>
    /// Maps the fourth value of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline mapItem4 (mapping: 'T -> 'U) (tuple: '``('A * 'B * 'C * 'T * ..)``) = MapItem4.Invoke mapping tuple : '``('A * 'B * 'C * 'U * ..)``

    /// <summary>
    /// Maps the fifth value of a tuple.
    /// </summary>
    /// <category index="20">Tuple</category>
    let inline mapItem5 (mapping: 'T -> 'U) (tuple: '``('A * 'B * 'C * 'D * 'T * ..)``) = MapItem5.Invoke mapping tuple : '``('A * 'B * 'C * 'D * 'U * ..)``
    
    
    #if !FABLE_COMPILER
    
    // Converter

    /// <summary>
    /// Converts using the explicit operator.
    /// </summary>
    /// <category index="21">Converter</category>
    let inline explicit (value: 'T) : 'U = Explicit.Invoke value

    #endif

    #if !FABLE_COMPILER

    /// <summary>
    /// Convert from a byte array value, given options of little-endian, and startIndex
    /// </summary>
    /// <category index="21">Converter</category>
    let inline ofBytesWithOptions< ^T when (OfBytes or ^T) : (static member OfBytes: ^T * OfBytes -> (byte[] * int * bool -> ^T))> (isLtEndian: bool) (startIndex: int) (value: byte[]) : 'T = OfBytes.Invoke isLtEndian startIndex value

    /// <summary>
    /// Convert from a byte array value, assuming little-endian
    /// </summary>
    /// <category index="21">Converter</category>
    let inline ofBytes< ^T when (OfBytes or ^T) : (static member OfBytes: ^T * OfBytes -> (byte[] * int * bool -> ^T))> (value: byte[]) : 'T = OfBytes.Invoke true 0 value

    /// <summary>
    /// Convert from a byte array value, assuming big-endian
    /// </summary>
    /// <category index="21">Converter</category>
    let inline ofBytesBE< ^T when (OfBytes or ^T) : (static member OfBytes: ^T * OfBytes -> (byte[] * int * bool -> ^T))> (value: byte[]) : 'T = OfBytes.Invoke false 0 value

    /// <summary>
    /// Convert to a byte array value, assuming little endian
    /// </summary>
    /// <category index="21">Converter</category>
    let inline toBytes value : byte[] = ToBytes.Invoke true value

    /// <summary>
    /// Convert to a byte array value, assuming big endian
    /// </summary>
    /// <category index="21">Converter</category>
    let inline toBytesBE value : byte[] = ToBytes.Invoke false value

    #endif

    #if !FABLE_COMPILER

    /// <summary>
    /// Converts to a value from its string representation.
    /// </summary>
    /// <category index="21">Converter</category>
    let inline parse< ^T when (Parse or ^T) : (static member Parse: ^T * Parse -> (string -> ^T))> (value: string) : 'T = Parse.Invoke value

    /// <summary>
    /// Converts to a value from its string representation. Returns None if the convertion doesn't succeed.
    /// </summary>
    /// <category index="21">Converter</category>
    let inline tryParse< ^T when (TryParse or ^T) : (static member TryParse: ^T * TryParse -> (string -> ^T option))> (value: string) : 'T option = TryParse.Invoke value


    // Numerics

    /// <summary>Gets a value that represents the number 1 (one).</summary>
    /// <category index="22">Numerics</category>
    let inline getOne () = One.Invoke ()

    /// <summary>A value that represents the 1 element.</summary>
    /// <category index="22">Numerics</category>
    let inline one< ^Num when (One or ^Num) : (static member One : ^Num * One -> ^Num) > : ^Num = One.Invoke ()

    /// <summary>Divides one number by another, returns a tuple with the result and the remainder.</summary>
    /// <category index="22">Numerics</category>
    let inline divRem (dividend: 'Num) (divisor: 'Num) : 'Num * 'Num = DivRem.Invoke dividend divisor

    /// <summary>Gets the smallest possible value.</summary>
    /// <category index="22">Numerics</category>
    let inline getMinValue () = MinValue.Invoke ()

    /// <summary>The smallest possible value.</summary>
    /// <category index="22">Numerics</category>
    let inline minValue< ^Num when (MinValue or ^Num) : (static member MinValue : ^Num * MinValue -> ^Num) > : ^Num = MinValue.Invoke ()

    /// <summary>Gets the largest possible value.</summary>
    /// <category index="22">Numerics</category>
    let inline getMaxValue () = MaxValue.Invoke ()

    /// <summary>The largest possible value.</summary>
    /// <category index="22">Numerics</category>
    let inline maxValue< ^Num when (MaxValue or ^Num) : (static member MaxValue : ^Num * MaxValue -> ^Num) > : ^Num = MaxValue.Invoke ()

    #endif

    #if !FABLE_COMPILER

    /// <summary>Converts from BigInteger to the inferred destination type.</summary>
    /// <category index="22">Numerics</category>
    let inline fromBigInt (x: bigint) : 'Num = FromBigInt.Invoke x

    /// <summary>Converts to BigInteger.</summary>
    /// <category index="22">Numerics</category>
    let inline toBigInt (x: 'Integral) : bigint = ToBigInt.Invoke x

    /// <summary>Gets the pi number.</summary>
    /// <category index="22">Numerics</category>
    let inline getPi () : 'Floating = Pi.Invoke ()

    /// <summary>The pi number.</summary>
    /// <category index="22">Numerics</category>
    let inline pi< ^Num when (Pi or ^Num) : (static member Pi : ^Num * Pi -> ^Num) > : ^Num = Pi.Invoke ()

    /// <summary>Additive inverse of the number.</summary>
    /// <category index="22">Numerics</category>
    let inline negate (x: 'Num) : 'Num = x |> TryNegate.Invoke |> function Ok x -> x | Error e -> raise e

    /// <summary>Additive inverse of the number.</summary>
    /// <category index="22">Numerics</category>
    /// Works also for unsigned types (Throws an exception if there is no inverse).
    let inline negate' (x: 'Num) : 'Num = x |> TryNegate'.Invoke |> function Ok x -> x | Error e -> raise e

    /// <summary>
    /// Additive inverse of the number.
    /// Works also for unsigned types (Returns none if there is no inverse).
    /// </summary>
    /// <category index="22">Numerics</category>
    let inline tryNegate' (x: 'Num) : 'Num option = TryNegate'.Invoke x |> function Ok x -> Some x | Error _ -> None

    /// <summary>Subtraction between two numbers. Throws an error if the result is negative on unsigned types.</summary>
    /// <category index="22">Numerics</category>
    let inline subtract (x: 'Num) (y: 'Num) : 'Num = Subtract.Invoke x y

    /// <summary>Subtraction between two numbers. Returns None if the result is negative on unsigned types.</summary>
    /// <category index="22">Numerics</category>
    let inline trySubtract (x: 'Num) (y: 'Num) : 'Num option = y |> TrySubtract.Invoke x |> function Ok x -> Some x | Error _ -> None

    /// <summary>Division between two numbers. If the numbers are not divisible throws an error.</summary>
    /// <category index="22">Numerics</category>
    let inline div (dividend: 'Num) (divisor: 'Num) : 'Num = Divide.Invoke dividend divisor
    
    /// <summary>Division between two numbers. Returns None if the numbers are not divisible.</summary>
    /// <category index="22">Numerics</category>
    let inline tryDiv (dividend: 'Num) (divisor: 'Num) : 'Num option = divisor |> TryDivide.Invoke dividend |> function Ok x -> Some x | Error _ -> None

    /// <summary>Square root of a number of any type. Throws an exception if there is no square root.</summary>
    /// <category index="22">Numerics</category>
    let inline sqrt x = x |> Sqrt.Invoke

    /// <summary>Square root of a number of any type. Returns None if there is no square root.</summary>
    /// <category index="22">Numerics</category>
    let inline trySqrt x = x |> TrySqrt.Invoke |> function Ok x -> Some x | Error _ -> None

    /// <summary>Square root of an integral number.</summary>
    /// <category index="22">Numerics</category>
    let inline isqrt (x: 'Integral) : 'Integral = x |> TrySqrtRem.Invoke |> function Ok (x, _) -> x | Error e -> raise e

    /// <summary>Square root of an integral number.</summary>
    /// <category index="22">Numerics</category>
    let inline sqrtRem (x: 'Integral) : 'Integral*'Integral = x |> TrySqrtRem.Invoke |> function Ok x -> x | Error e -> raise e

    /// <summary>Sign of the given number
    /// <para/>   Rule: signum x * abs x = x </summary>
    /// <category index="22">Numerics</category>
    /// 
    /// <param name="value">The input value.</param>
    /// <returns>-1, 0, or 1 depending on the sign of the input.</returns>
    let inline signum (value: 'Num) : 'Num = Signum.Invoke value

    /// <summary>Sign of the given number
    ///           Works also for unsigned types. 
    /// <para/>   Rule: signum x * abs x = x </summary>
    /// <category index="22">Numerics</category>
    /// 
    /// <param name="value">The input value.</param>
    /// <returns>-1, 0, or 1 depending on the sign of the input.</returns>
    let inline signum' (value: 'Num) : 'Num = Signum'.Invoke value

    /// <summary> Gets the absolute value of the given number.
    /// <para/>   Rule: signum x * abs x = x </summary>
    /// <category index="22">Numerics</category>
    /// 
    /// <param name="value">The input value.</param>
    /// <returns>The absolute value of the input.</returns>
    let inline abs (value: 'Num) : 'Num = Abs.Invoke value

    /// <summary> Gets the absolute value of the given number.
    ///           Works also for unsigned types. 
    /// <para/>   Rule: signum x * abs x = x </summary>
    /// <category index="22">Numerics</category>
    /// 
    /// <param name="value">The input value.</param>
    /// <returns>The absolute value of the input.</returns>
    let inline abs' (value: 'Num) : 'Num = Abs'.Invoke value

#endif

#if !FABLE_COMPILER

    // Additional functions

    /// <summary>
    /// Reduces using alternative operator `&lt;|&gt;`.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline choice (x: '``Foldable<'Alternative<'T>>``) = Choice.Invoke x : '``Alternative<'T>>``

    /// <summary>
    /// Generic filter operation for MonadZero. It returns all values satisfying the predicate, if the predicate returns false will use the empty value.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline mfilter (predicate: 'T->bool) (m: '``MonadZero<'T>``) : '``MonadZero<'T>`` = m >>= fun a -> if predicate a then result a else Empty.Invoke ()

    /// <summary>
    /// Folds the sum of all monoid elements in the Foldable.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline sum (x: '``Foldable<'Monoid>``) : 'Monoid = fold (++) (getZero () : 'Monoid) x

    /// <summary>
    /// Folds the sum of all monoid elements in the Foldable resulting of applying the projection.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline sumBy ([<InlineIfLambda>] projection: 'T -> 'Monoid) (x: '``FoldableFunctor<'T>``) : 'Monoid =        
        fold (++) (getZero () : 'Monoid) (map projection x)

    /// <summary>
    /// Converts using the implicit operator. 
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline implicit (x: ^T) = ((^R or ^T) : (static member op_Implicit : ^T -> ^R) x) : ^R

    
    /// <summary>
    /// An active recognizer for a generic value parser.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let inline (|Parsed|_|) str : 'T option = tryParse str

#endif
*)
    /// <summary>
    /// An active pattern to match strings in a case-insensitive way.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let (|CiString|_|) (ciString: string) (source: string) : unit option =
        let ciString = nullArgCheck (nameof ciString) ciString
        let source   = nullArgCheck (nameof source)   source

        match source with
        | s when s.Equals(ciString, StringComparison.OrdinalIgnoreCase) -> Some ()
        | _ -> None

    
    /// <summary>
    /// An active pattern to match AggregateException and extract its inner exceptions as a list.
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let (|AggregateException|_|) (exn: exn) : exn list option =
        let exn = nullArgCheck (nameof exn) exn

        match exn with
        | :? AggregateException as aex -> aex.InnerExceptions |> Seq.toList |> Some
        | _ -> None

    /// <summary>
    /// Safely dispose a resource (includes null-checking).
    /// </summary>
    /// <category index="23">Additional Functions</category>
    let dispose (resource: System.IDisposable) = match resource with null -> () | x -> x.Dispose ()

(*
#if !FABLE_COMPILER

    /// <summary>Additional operators for Arrows related functions which shadows some F# operators for bitwise functions.</summary>
    module Arrows =
    
        /// <summary>Right-to-left morphism composition.</summary>
        /// <category index="24">Arrow Functions</category>
        let inline (<<<) f g = catComp f g
        
        /// <summary>Left-to-right morphism composition.</summary>
        /// <category index="24">Arrow Functions</category>
        let inline (>>>) f g = catComp g f
        
        /// <summary>Sends the input to both argument arrows and combine their output. Also known as fanout.</summary>
        /// <category index="24">Arrow Functions</category>
        let inline (&&&) (f: '``Arrow<'T,'U1>``) (g: '``Arrow<'T,'U2>``) : '``Arrow<'T,('U1 * 'U2)>`` = Fanout.Invoke f g

        /// <summary>Splits the input between the two argument arrows and merge their outputs. Also known as fanin.</summary>
        /// <category index="24">Arrow Functions</category>
        let inline (|||) (f: '``ArrowChoice<'T,'V>``) (g: '``ArrowChoice<'U,'V>``) : '``ArrowChoice<Choice<'U,'T>,'V>`` = Fanin.Invoke f g

#endif
*)