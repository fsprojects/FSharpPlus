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


    /// Foldable

    /// <summary>Applies a function to each element of the foldable, starting from the end, threading an accumulator argument
    /// through the computation. If the input function is <c>f</c> and the elements are <c>i0...iN</c> then 
    /// computes <c>f i0 (...(f iN s))</c>.</summary>
    /// <category index="11">Foldable</category>
    /// <param name="folder">The function to update the state given the input elements.</param>
    /// <param name="foldable">The input foldable.</param>
    /// <param name="state">The initial state.</param>
    /// <returns>The state object after the folding function is applied to each element of the foldable.</returns>
    let inline foldBack (folder: 'T->'State->'State) (foldable: '``Foldable<'T>``) (state: 'State) : 'State = FoldBack.Invoke folder state foldable

    /// <summary>Applies a function to each element of the foldable, threading an accumulator argument
    /// through the computation. Take the second argument, and apply the function to it
    /// and the first element of the foldable. Then feed this result into the function along
    /// with the second element and so on. Return the final result.
    /// If the input function is <c>f</c> and the elements are <c>i0...iN</c> then 
    /// computes <c>f (... (f s i0) i1 ...) iN</c>.</summary>
    /// <category index="11">Foldable</category>
    /// <param name="folder">The function to update the state given the input elements.</param>
    /// <param name="state">The initial state.</param>
    /// <param name="foldable">The input foldable.</param>
    /// <returns>The final state value.</returns>
    let inline fold (folder: 'State->'T->'State) (state: 'State) (foldable: '``Foldable<'T>``) : 'State = Fold.Invoke folder state foldable

    /// <summary>
    /// Folds by mapping all values to a Monoid
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline foldMap (f: 'T->'Monoid) (x: '``Foldable<'T>``) : 'Monoid = FoldMap.Invoke f x

    /// <summary>Builds a list from the given foldable.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The list of foldable elements.</returns>
    let inline toList source : 'T list = ToList.Invoke source

    /// <summary>Builds an array from the given foldable.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The array of foldable elements.</returns>
    let inline toArray source : 'T [] = ToArray.Invoke source

    /// <summary>Views the given foldable as a sequence.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The sequence of elements in the foldable.</returns>
    let inline toSeq (source: '``Foldable<'T>``) = ToSeq.Invoke source : seq<'T>

    /// <summary>Tests if any element of the list satisfies the given predicate.</summary>
    /// <category index="11">Foldable</category>
    ///
    /// <remarks>The predicate is applied to the elements of the input foldable. If any application 
    /// returns true then the overall result is true and no further elements are tested. 
    /// Otherwise, false is returned.</remarks>
    /// <param name="predicate">The function to test the input elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <returns>True if any element satisfies the predicate.</returns>
    let inline exists (predicate: 'T->bool) (source: '``Foldable<'T>``) = Exists.Invoke predicate source : bool

    /// <summary>Tests if all elements of the collection satisfy the given predicate.</summary>
    /// <category index="11">Foldable</category>
    ///
    /// <remarks>The predicate is applied to the elements of the input foldable. If any application 
    /// returns false then the overall result is false and no further elements are tested. 
    /// Otherwise, true is returned.</remarks>
    /// <param name="predicate">The function to test the input elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <returns>True if all of the elements satisfy the predicate.</returns>
    let inline forall (predicate: 'T->bool) (source: '``Foldable<'T>``) = ForAll.Invoke predicate source : bool

    /// <summary>Gets the first element for which the given function returns true.
    /// Raises <c>KeyNotFoundException</c> if no such element exists.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="predicate">The function to test the input elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <exception cref="System.Collections.Generic.KeyNotFoundException">Thrown if the predicate evaluates to false for
    /// all the elements of the foldable.</exception>
    /// <returns>The first element that satisfies the predicate.</returns>
    let inline find (predicate: 'T->bool) (source: '``Foldable<'T>``) = Find.Invoke predicate source : 'T

    /// <summary>Gets the first element for which the given function returns true.
    /// Returns None if no such element exists.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="predicate">The function to test the input elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <returns>The first element for which the predicate returns true, or None if
    /// every element evaluates to false.</returns>
    let inline tryFind (predicate: 'T->bool) (source: '``Foldable<'T>``) = TryFind.Invoke predicate source : 'T option

    /// <summary>Applies the given function to successive elements, returning the first
    /// result where function returns <c>Some(x)</c> for some x. If no such
    /// element exists then raise <c>System.Collections.Generic.KeyNotFoundException</c></summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="chooser">The function to generate options from the elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <exception cref="System.Collections.Generic.KeyNotFoundException">Thrown when the foldable is empty.</exception>
    /// <returns>The first resulting value.</returns>
    let inline pick (chooser: 'T->'U option) (source: '``Foldable<'T>``) = Pick.Invoke chooser source : 'U

    /// <summary>Applies the given function to successive elements, returning <c>Some(x)</c> the first
    /// result where function returns <c>Some(x)</c> for some x. If no such element 
    /// exists then return <c>None</c>.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="chooser">The function to generate options from the elements.</param>
    /// <param name="source">The input foldable.</param>
    /// <returns>The first resulting value or None.</returns>
    let inline tryPick (chooser: 'T->'U option) (source: '``Foldable<'T>``) = TryPick.Invoke chooser source : 'U option

    /// <summary>
    /// Folds the source, inserting a separator between each element.
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline intercalate (sep: 'Monoid) (source: '``Foldable<'Monoid>``) = Intercalate.Invoke sep source : 'Monoid

    /// <summary>Gets the first element of the foldable.</summary>
    /// <category index="11">Foldable</category>
    ///
    /// <param name="source">The input flodable.</param>
    /// <exception cref="System.ArgumentException">Thrown when the foldable is empty.</exception>
    /// <returns>The first element of the foldable.</returns>
    let inline head (source: '``Foldable<'T>``) = Head.Invoke source : 'T

    /// <summary>Gets the first element of the foldable, or
    /// <c>None</c> if the foldable is empty.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The first element of the foldable or None.</returns>
    let inline tryHead (source: '``Foldable<'T>``) = TryHead.Invoke source : 'T option

    /// <summary>Gets the last element of the foldable, or
    /// <c>None</c> if the foldable is empty.</summary>
    /// <category index="11">Foldable</category>
    /// <remarks>Unsafe for infinite sequence input.</remarks>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The last element of the foldable or None.</returns>
    let inline tryLast (source: '``Foldable<'T>``) = TryLast.Invoke source : 'T option

    /// <summary>Gets the number of elements in the foldable.</summary>
    /// <category index="11">Foldable</category>
    /// 
    /// <param name="source">The input foldable.</param>
    /// <returns>The length of the foldable.</returns>
    let inline length (source: '``Foldable<'T>``) : int = Length.Invoke source

    /// <summary>
    /// Gets the maximum value in the foldable
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline maximum (source: '``Foldable<'T>``) = Max.Invoke source : 'T when 'T : comparison

    /// <summary>
    /// Gets the minimum value in the foldable
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline minimum (source: '``Foldable<'T>``) = Min.Invoke source : 'T when 'T : comparison

    /// <summary>
    /// Gets the maximum value after projecting in the foldable
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline maxBy (projection: 'T->'U when 'U : comparison) (source: '``Foldable<'T>``) = MaxBy.Invoke projection source : 'T

    /// <summary>
    /// Gets the minimum value after projecting in the foldable
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline minBy (projection: 'T->'U when 'U : comparison) (source: '``Foldable<'T>``) = MinBy.Invoke projection source : 'T

    /// <summary>
    /// Gets the nth value in the foldable - i.e. at position 'n'
    /// </summary>
    /// <category index="11">Foldable</category>
    let inline nth (n: int) (source: '``Foldable<'T>``) : 'T = Nth.Invoke n source

    // Reducible

    /// <summary>Applies a function to each element of the reducible, threading an accumulator argument
    /// through the computation. Apply the function to the first two elements of the reducible.
    /// Then feed this result into the function along with the third element and so on. 
    /// Return the final result. If the input function is <c>f</c> and the elements are <c>i0...iN</c> then computes 
    /// <c>f (... (f i0 i1) i2 ...) iN</c>.</summary>
    /// <category index="12">Reducible</category>
    /// 
    /// <param name="reduction">The function to reduce two reducible elements to a single element.</param>
    /// <param name="source">The input reducible.</param>
    /// <returns>The final reduced value.</returns>
    let inline reduce reduction (source: '``Reducible<'T>``) = Reduce.Invoke reduction source : 'T


// Traversable

    /// <summary>
    /// Map each element of a structure to an action, evaluate these actions from left to right, and collect the results.
    /// </summary>
    /// <category index="13">Traversable</category>
    let inline traverse (f: 'T->'``Functor<'U>``) (t: '``Traversable<'T>``) : '``Functor<'Traversable<'U>>`` = Traverse.Invoke f t

    /// <summary>
    /// Evaluate each action in the structure from left to right, and collect the results.
    /// </summary>
    /// <category index="13">Traversable</category>
    let inline sequence (t: '``Traversable<'Functor<'T>>``) : '``Functor<'Traversable<'T>>`` = Sequence.Invoke t


    // Traversable (Parallel / Pointwise)

    /// <summary>
    /// Map each element of a structure to an action, evaluate these actions from left to right, pointwise, and/or in parallel, and collect the results.
    /// </summary>
    /// <category index="13">Traversable</category>
    let inline gather (f: 'T->'``ZipFunctor<'U>``) (t: '``Traversable<'T>``) : '``ZipFunctor<'Traversable<'U>>`` = Gather.Invoke f t

    /// <summary>
    /// Evaluate each action in the structure from left to right, pointwise, and/or in parallel, and collect the results.
    /// </summary>
    /// <category index="13">Traversable</category>
    let inline transpose (t: '``Traversable<'ZipFunctor<'T>>``) : '``ZipFunctor<'Traversable<'T>>`` = Transpose.Invoke t

    
    // Bifoldable

    /// <summary>
    /// Combines the elements of a structure, given ways of mapping them to a Common Combinators monoid.
    /// </summary>
    /// <category index="14">Bifoldable</category>
    let inline bifoldMap (f: 'T1->'Monoid) (g: 'T2->'Monoid) (source: '``Bifoldable<'T1,'T2>``) = BifoldMap.Invoke f g source

    /// <summary>
    /// Combines the elements of a structure in a right associative manner.
    /// </summary>
    /// <category index="14">Bifoldable</category>
    let inline bifold (leftFolder: 'State -> 'T1 -> 'State) (rightFolder: 'State -> 'T2 -> 'State) (state: 'State) (source: '``Bifoldable<'T1,'T2>``) = Bifold.Invoke leftFolder rightFolder state source
    
    /// <summary>
    /// Combines the elements of a structure in a left associative manner.
    /// </summary>
    /// <category index="14">Bifoldable</category>
    let inline bifoldBack (leftFolder: 'T1 -> 'State -> 'State) (rightFolder: 'T2 -> 'State -> 'State) (source: '``Bifoldable<'T1,'T2>``) (state: 'State) : 'State = BifoldBack.Invoke leftFolder rightFolder state source

    /// <summary>
    /// Combines the elements of a structure using a monoid.
    /// </summary>
    /// <category index="14">Bifoldable</category>
    let inline bisum (source: '``Bifoldable<'Monoid,'Monoid>``) : 'Monoid = Bisum.Invoke source

    
    // Bitraversable

    /// <summary>
    /// Evaluates the relevant functions at each element in the structure, running the action, and builds a new structure with the same shape, using the results produced from sequencing the actions.
    /// </summary>
    /// <category index="15">Bitraversable</category>
    let inline bitraverse (f: 'T1->'``Functor<'T2>``) (g: 'U1->'``Functor<'U2>``) (source: '``Bitraversable<'T1,'U1>``) : '``Functor<'Bitraversable<'T2,'U2>>`` = Bitraverse.Invoke f g source

    /// <summary>
    /// Sequences all the actions in a structure, building a new structure with the same shape using the results of the actions.
    /// </summary>
    /// <category index="15">Bitraversable</category>
    let inline bisequence (source: '``Bitraversable<'Functor<'T>,'Functor<'U>>``) : '``Functor<'Bitraversable<'T,'U>>`` = Bisequence.Invoke source


    
    // Indexable

    /// <summary>
    /// Gets an item from the given index.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline item (n: 'K) (source: '``Indexed<'T>``) : 'T = Item.Invoke n source

    /// <summary>
    /// Tries to get an item from the given index.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline tryItem (n: 'K) (source: '``Indexed<'T>``) : 'T option = TryItem.Invoke n source

    /// <summary>
    /// Mutates an item at the given key/index.
    /// </summary>
    /// <param name="item">The key/index where to set the value.</param>
    /// <param name="value">The value to set.</param>
    /// <param name="source">The input collection.</param>
    /// <returns>unit</returns>
    /// <remarks>This function requires that the source type has a mutable indexer.</remarks>
    /// <category index="16">Indexable</category>
    let inline setItem (item: 'K) (value: 'T) (source: ^``Indexed<'T>``) = (^``Indexed<'T>`` : (member set_Item : 'K -> 'T -> unit) (source, item, value))

    /// <summary>
    /// Maps with access to the index.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline mapi (mapping: 'K->'T->'U) (source: '``FunctorWithIndex<'T>``) : '``FunctorWithIndex<'U>`` = MapIndexed.Invoke mapping source
   
    /// <summary>
    /// Choose with access to the index.
    /// </summary>
    /// <param name="mapping">The mapping function, taking index and element as parameters.</param>
    /// <param name="source">The input collection.</param>
    /// <category index="16">Indexable</category>
    let inline choosei (mapping: 'K->'T->'U option) (source: '``FunctorWithIndex<'T>``) : '``FunctorWithIndex<'U>`` = ChooseIndexed.Invoke mapping source

    /// <summary>
    /// Maps an action with access to an index.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline iteri (action: 'K->'T->unit) (source: '``FunctorWithIndex<'T>``) : unit = IterateIndexed.Invoke action source

    /// <summary>
    /// Left-associative fold of an indexed container with access to the index i.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline foldi (folder: 'State->'K->'T->'State) (state: 'State) (source: '``FoldableWithIndex<'T>``) : 'State = FoldIndexed.Invoke folder state source

    /// <summary>
    /// Traverses an indexed container. Behaves exactly like a regular traverse except that the traversing function also has access to the key associated with a value.
    /// </summary>
    /// <category index="16">Indexable</category>
    let inline traversei (f: 'K->'T->'``Applicative<'U>``) (t: '``Traversable<'T>>``) : '``Applicative<'Traversable<'U>>`` = TraverseIndexed.Invoke f t

    /// <summary>
    /// Gets the index of the first element in the source
    /// that satisfies the given predicate.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="predicate">
    /// The function to test the input elements.
    /// </param>
    /// <param name="source">The input collection.</param>
    /// <returns> 
    /// The index of the first element that satisfies the predicate.
    /// </returns>
    /// <exception cref="System.ArgumentException">
    /// Thrown if the predicate evaluates to false for all the elements of the source.
    /// </exception>
    let inline findIndex (predicate: 'T -> bool) (source: '``Indexable<'T>``) : 'Index = FindIndex.Invoke predicate source

    /// <summary>
    /// Gets the index of the first element in the source
    /// that satisfies the given predicate.
    /// Returns <c>None</c> if not found.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="predicate">
    /// The function to test the input elements.
    /// </param>
    /// <param name="source">The input collection.</param>
    /// <returns> 
    /// The index of the first element that satisfies the predicate, or <c>None</c>.
    /// </returns>
    let inline tryFindIndex (predicate: 'T -> bool) (source: '``Indexable<'T>``) : 'Index option = TryFindIndex.Invoke predicate source

    /// <summary>
    /// Gets the index of the first occurrence of the specified slice in the source.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="slice">The slice to be searched.</param>
    /// <param name="source">The input collection.</param>
    /// <exception cref="System.ArgumentException">
    /// Thrown when the slice was not found in the source.
    /// </exception>
    /// <returns>
    /// The index of the slice.
    /// </returns>
    let inline findSliceIndex (slice: '``Indexable<'T>``) (source: '``Indexable<'T>``) : 'Index = FindSliceIndex.Invoke slice source

    /// <summary>
    /// Gets the index of the first occurrence of the specified slice in the source.
    /// Returns <c>None</c> if not found.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="slice">The slice to be searched.</param>
    /// <param name="source">The input collection.</param>
    /// <returns>
    /// The index of the slice or <c>None</c>.
    /// </returns>
    let inline tryFindSliceIndex (slice: '``Indexable<'T>``) (source: '``Indexable<'T>``) : 'Index option = TryFindSliceIndex.Invoke slice source

    /// <summary>
    /// Gets the index of the last occurrence of the specified slice in the source.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="slice">The slice to be searched.</param>
    /// <param name="source">The input collection.</param>
    /// <exception cref="System.ArgumentException">
    /// Thrown when the slice was not found in the source.
    /// </exception>
    /// <returns>
    /// The index of the slice.
    /// </returns>
    let inline findLastSliceIndex (slice: '``Indexable<'T>``) (source: '``Indexable<'T>``) : 'Index = FindLastSliceIndex.Invoke slice source

    /// <summary>
    /// Gets the index of the last occurrence of the specified slice in the source.
    /// Returns <c>None</c> if not found.
    /// </summary>
    /// <category index="16">Indexable</category>
    /// 
    /// <param name="slice">The slice to be searched.</param>
    /// <param name="source">The input collection.</param>
    /// <returns>
    /// The index of the slice or <c>None</c>.
    /// </returns>
    let inline tryFindLastSliceIndex (slice: '``Indexable<'T>``) (source: '``Indexable<'T>``) : 'Index option = TryFindLastSliceIndex.Invoke slice source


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
