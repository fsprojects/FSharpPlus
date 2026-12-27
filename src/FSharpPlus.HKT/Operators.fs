namespace FSharpPlus

open FSharpPlus.Control

#nowarn 0077 // Member constraints with the name 'set_Item' ...

/// Generic functions and operators
[<AutoOpenAttribute>]
module Operators =

    (*
    // Category ---------------------------------------------------------------

    /// <summary>
    /// Gets the identity morphism.
    /// </summary>
    /// <category index="7">Category</category>
    let inline getCatId () = Id.Invoke () : '``Category<'T,'T>``

    /// <summary>
    /// The identity morphism.
    /// </summary>
    /// <category index="7">Category</category>
    let inline catId< ^``Category<'T,'T>`` when (Id or ^``Category<'T,'T>``) : (static member Id : ^``Category<'T,'T>`` * Id -> ^``Category<'T,'T>``) > = Id.Invoke () : '``Category<'T,'T>``

    /// <summary>
    /// Right-to-left morphism composition.
    /// </summary>
    /// <category index="7">Category</category>
    let inline catComp (f: '``Category<'U,'V>``) (g: '``Category<'T,'U>``) : '``Category<'T,'V>`` = Comp.Invoke f g
    *)


    // Arrow ------------------------------------------------------------------

    /// <summary>
    /// Lifts a function to an arrow.
    /// </summary>
    /// <category index="8">Arrow</category>
    let inline arr (f: 'T -> 'U) : '``Arrow<'T,'U>`` = Arr.Invoke f

    /// <summary>
    /// Sends the first component of the input through the argument arrow, and copy the rest unchanged to the output.
    /// </summary>
    /// <category index="8">Arrow</category>
    let inline arrFirst (f: '``Arrow<'T,'U>``) : '``Arrow<('T * 'V),('U * 'V)>`` = ArrFirst.Invoke f

    /// <summary>
    /// Sends the second component of the input through the argument arrow, and copy the rest unchanged to the output.
    /// </summary>
    /// <category index="8">Arrow</category>
    let inline arrSecond (f: '``Arrow<'T,'U>``) : '``Arrow<('V * 'T),('V * 'U)>`` = ArrSecond.Invoke f

    /// <summary>
    /// Splits the input between the two argument arrows and combine their output. Note that this is in general not a functor.
    /// </summary>
    /// <category index="8">Arrow</category>
    let inline ( *** ) (f: '``Arrow<'T1,'U1>``) (g: '``Arrow<'T2,'U2>``) : '``Arrow<('T1 * 'T2),('U1 * 'U2)>`` = ArrCombine.Invoke f g

    /// <summary>
    /// Sends the input to both argument arrows and combine their output. Also known as the (&amp;&amp;&amp;) operator.
    /// </summary>
    /// <category index="8">Arrow</category>
    let inline fanout (f: '``Arrow<'T,'U1>``) (g: '``Arrow<'T,'U2>``) : '``Arrow<'T,('U1 * 'U2)>`` = Fanout.Invoke f g


    // Arrow Choice------------------------------------------------------------

    /// <summary>
    /// Splits the input between the two argument arrows and merge their outputs. Also known as the (|||) operator.
    /// </summary>
    /// <category index="9">Arrow Choice</category>
    let inline fanin (f: '``ArrowChoice<'T,'V>``) (g: '``ArrowChoice<'U,'V>``) : '``ArrowChoice<Choice<'U,'T>,'V>`` = Fanin.Invoke f g

    /// <summary>
    /// Splits the input between both argument arrows, retagging and merging their outputs. Note that this is in general not a functor.
    /// </summary>
    /// <category index="9">Arrow Choice</category>
    let inline (+++) (f: '``ArrowChoice<'T1,'U1>``) (g: '``ArrowChoice<'T2,'U2>``) : '``ArrowChoice<Choice<'T2,'T1>,Choice<'U2,'U1>>`` = AcMerge.Invoke f g

    /// <summary>
    /// Feeds marked inputs through the left argument arrow, passing the rest through unchanged to the output.
    /// </summary>
    /// <category index="9">Arrow Choice</category>
    let inline left (f: '``ArrowChoice<'T,'U>``) : '``ArrowChoice<Choice<'V,'T>,Choice<'V,'U>>`` = AcLeft.Invoke f

    /// <summary>
    /// Feeds marked inputs through the right argument arrow, passing the rest through unchanged to the output.
    /// </summary>
    /// <category index="9">Arrow Choice</category>
    let inline right (f: '``ArrowChoice<'T,'U>``) : '``ArrowChoice<Choice<'T,'V>,Choice<'U,'V>>`` = AcRight.Invoke f


    // Arrow Apply ------------------------------------------------------------

    /// <summary>
    /// Applies an arrow produced as the output of some previous computation to an input, producing its output as the output of app.
    /// </summary>
    /// <category index="10">Arrow Apply</category>
    let inline getApp () = App.Invoke () : '``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>``

    /// <summary>
    /// Applies an arrow produced as the output of some previous computation to an input, producing its output as the output of app.
    /// </summary>
    /// <category index="10">Arrow Apply</category>
    let inline app< ^``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>`` when (App or ^``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>``) : (static member App : ^``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>`` * App -> ^``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>``) > =
        App.Invoke () : '``ArrowApply<('ArrowApply<'T,'U> * 'T)>,'U)>``


    // Monad Transformers

    /// <summary>
    /// Lifts a computation from the inner monad to the constructed monad.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline lift (x: '``Monad<'T>``) : '``MonadTrans<'Monad<'T>>`` = Lift.Invoke x

    /// <summary>
    /// A specialized lift for Async&lt;'T&gt; which is able to bring an Async value from any depth of monad-layers.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline liftAsync (x: Async<'T>) : '``MonadAsync<'T>`` = LiftAsync.Invoke x

    /// <summary>
    /// Calls a function with the current continuation as its argument (call-with-current-continuation).
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline callCC (f: ('T->'``MonadCont<'R,'U>``) -> '``MonadCont<'R,'T>``) : '``MonadCont<'R,'T>`` = CallCC.Invoke f

    /// <summary>
    /// The state from the internals of the monad.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline get< ^``MonadState<'S, 'S>`` when ^``MonadState<'S, 'S>`` : (static member Get : ^``MonadState<'S, 'S>``)> = (^``MonadState<'S, 'S>`` : (static member Get : _) ())

    /// <summary>
    /// Gets a value which depends on the current state.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    // type inf problem -> let inline gets (f: 'S -> 'T) : '``MonadState<'S, 'T>`` = get |> if FSharpPlus.Internals.Prelude.opaqueId false then liftM f else Map.InvokeOnInstance f

    /// <summary>
    /// Replaces the state inside the monad.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline put (x: 'S) : '``MonadState<'S, unit>`` = Put.Invoke x

    /// <summary>
    /// Modifies the state inside the monad by applying a function.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    // type inf problem -> let inline modify (f: 'S -> 'S) : '``MonadState<'S, unit>`` = get >>= (Put.Invoke << f)

    /// <summary>The environment from the monad.</summary>
    /// <category index="18">Monad Transformers</category>
    let inline ask< ^``MonadReader<'R,'T>`` when ^``MonadReader<'R,'T>`` : (static member Ask : ^``MonadReader<'R,'T>``)> = (^``MonadReader<'R,'T>`` : (static member Ask : _) ())

    /// <summary> Executes a computation in a modified environment. </summary>
    /// <category index="18">Monad Transformers</category>
    /// 
    /// <param name="f"> The function to modify the environment.    </param>
    /// <param name="m"> Reader to run in the modified environment. </param>
    let inline local (f: 'R1->'R2) (m: '``MonadReader<'R2,'T>``) : '``MonadReader<'R1,'T>`` = Local.Invoke f m

    /// <summary>
    /// Embeds a simple writer action.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline tell (w: 'Monoid) : '``MonadWriter<'Monoid,unit>`` = Tell.Invoke w

    /// <summary> Executes the action <paramref name="m"/> and adds its output to the value of the computation. </summary>
    /// <category index="18">Monad Transformers</category>
    ///
    /// <param name="m">The action to be executed.</param>
    let inline listen (m: '``MonadWriter<'Monoid,'T>``) : '``MonadWriter<'Monoid,('T * 'Monoid)>`` = Listen.Invoke m

    /// <summary>
    /// Executes the action <paramref name="m"/>, which returns a value and a function, and returns the value, applying the function to the output.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline pass (m: '``MonadWriter<'Monoid,('T * ('Monoid -> 'Monoid))>``) : '``MonadWriter<'Monoid,'T>`` = Pass.Invoke m

    /// <summary>
    /// Throws an error value inside the Error monad.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline throw (error: 'E) : '``'MonadError<'E,'T>`` = Throw.Invoke error

    /// <summary>
    /// Executes a handler when the value contained in the Error monad represents an error.
    /// This is bindError flipped, which makes it useful when used as an operator.
    /// </summary>
    /// <example>
    /// <code>
    ///    let doSomeOperation x = ResultT &lt;| async {
    ///        if x &lt; 10 then return Ok 10
    ///        else return Error "failure" }
    ///
    ///    doSomeOperation &lt;/catch/&gt; (fun s -> throw ("The error was: " + s))
    /// </code>
    /// </example>
    /// <category index="18">Monad Transformers</category>
    let inline catch (value: '``'MonadError<'E1,'T>``) (handler: 'E1->'``'MonadError<'E2,'T>``) : '``'MonadError<'E2,'T>`` = Catch.Invoke value handler

    /// <summary>
    /// Executes a handler when the value contained in the Error monad represents an error.
    /// </summary>
    /// <category index="18">Monad Transformers</category>
    let inline bindError  (handler: 'E1->'``'MonadError<'E2,'T>``) (value: '``'MonadError<'E1,'T>``): '``'MonadError<'E2,'T>`` = Catch.Invoke value handler
