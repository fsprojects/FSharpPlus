# DESIGN GUIDELINES

F#+ is an F# base library intended for production use. Its design should therefore follow the guidelines below.

### Considerations before adding new functionality

- Consider whether the functionality belongs in F#+ or in a separate library, with or without a dependency on F#+. Technology-specific functionality generally belongs elsewhere, whereas functionality that extends the language itself may belong here. Some cases fall in between. Parsing is one example: parsing F# values is within the scope of this library, while parsing JSON and other specific formats is not.

- Should we add experimental or exotic code to this library?

  This is a trick question.

  Although the library targets production use, users are responsible for understanding the code they put into production. The library should not attempt to enforce performance, readability or scalability by restricting the available functionality. Moreover, production environments have different requirements, and neither performance nor scalability is necessarily a goal in every scenario.

### Naming

- Follow general F# guidelines and naming conventions.
- Prefer established F# conventions when naming new functions and operators, such as `foldBack` rather than `foldRight`.
- When no corresponding F# convention exists, consider conventions from other languages, preferably functional-first languages.
- Use consistent names for generic and module-specific functions, such as `map` rather than `fmap`.

### Addition of new functions

- Unlike F# Core, F#+ does not encourage good practices by withholding potentially useful but easily misused functions, such as `curry`. Responsibility for their appropriate use remains with the user.
- Generic operations should ideally have concrete counterparts, such as `map3`, `Option.map3` and `Result.map3`.
- Generic operations should ideally be associated with laws, without necessarily originating from category theory.
- Design related operations consistently across types, even when this involves performance trade-offs. Performance is a priority, but restricting functionality is not the means by which it should be achieved.
- Preserve referential transparency wherever practicable. Environmental dependencies, such as culture, should be neutral or explicitly supplied.

### API minimalism and type inference ergonomics

#### Prefer composition over API proliferation

One of the main advantages of functional programming is the ability to compose small, orthogonal functions into more complex operations.

F#+ should avoid introducing dedicated functions merely because they represent convenient compositions of existing operations.

A derived combinator may nevertheless be justified when it provides one or more of the following benefits:

- Weaker abstraction constraints.
- Meaningful performance improvements.
- Different or more desirable evaluation semantics.
- Clearer expression of a common intention.
- Improved type inference ergonomics.

Reducing the number of characters required to express a composition is not, by itself, sufficient justification for introducing a new function.

#### Distinguish horizontal and vertical redundancy

Not all API redundancy is equivalent.

**Horizontal redundancy** consists of introducing additional operations within the same abstraction that can already be expressed through straightforward composition. This should generally be discouraged unless the additional operation provides a meaningful benefit.

**Vertical redundancy** consists of exposing the same operation at both generic and concrete levels. This can be desirable, particularly given the limitations of F# type inference.

Consider, for example, a hypothetical operation `resultWhen`, which may initially appear redundant with the composition:

```fsharp
result >> filter predicate
```

However, a dedicated generic implementation:

```fsharp
let inline resultWhen predicate x =
    if predicate x then result x else empty
```

requires only an Alternative abstraction, whereas the composition additionally requires a filtering operation. The two implementations may also differ in their evaluation semantics.

This provides a justification for introducing the generic operation, but does not necessarily justify introducing its concrete counterparts. For those, type inference ergonomics becomes an important consideration.

Generic functions whose return type determines the target abstraction may require explicit type annotations. In some cases, explicit type arguments provide a convenient solution, as with:

```fsharp
tryParse<int> "42"
```

Here, a single type argument identifies the desired type.

However, this approach is less convenient for operations such as `resultWhen`, where both the element type and the resulting container type are generic. The caller generally wants to specify only the container type constructor while leaving the element type inferred.

F# does not natively support passing a type constructor alone as a generic type argument.

Concrete module functions provide a natural solution:

```fsharp
42 |> Option.resultWhen predicate
42 |> List.resultWhen predicate
42 |> Seq.resultWhen predicate
42 |> Array.resultWhen predicate
```

Module qualification resolves the target abstraction while preserving inference of the element type.

The justification for exposing these concrete counterparts is therefore independent of the justification for introducing the generic operation itself.

#### Maintain consistency across abstraction levels

When an operation is exposed at both generic and concrete levels, its name, argument order and semantics should remain consistent wherever possible.

Module qualification should serve as a means of selecting a concrete implementation without requiring users to learn a different vocabulary.

Exposing concrete counterparts of generic operations is not necessarily a violation of API minimalism. It can compensate for limitations of the language's type system and inference mechanisms without introducing new concepts.

#### Guiding principle

**Minimize the number of distinct operations, not necessarily the number of entry points.**

F#+ should favour a small, composable vocabulary of operations, consistently exposed across abstraction levels wherever doing so improves usability, type inference or discoverability.

### Modules

- Place generic operators and functions in `FSharpPlus.Operators`, except when they conflict with one another or with existing F# functionality. Conflicting operations should reside in modules that must be opened explicitly.
- Introduce new types and collections in separate files, preferably accompanied by modules containing let-bound functions, following idiomatic F# design.
- Add static members when required to satisfy the constraints of generic abstractions implemented by a type. Where equivalent let-bound functions exist, attributes may be used to hide the static members from tooling.
- Carefully justify the introduction of unary or binary operators into the automatically opened `FSharpPlus.Operators` module. The available operator vocabulary is limited, and each addition increases the likelihood of conflicts with other libraries. Explicitly opened modules provide an alternative.

### Overloaded Static members

- Default overloads and fallback mechanisms should be available to library users. Internally, however, prefer explicit implementations over reliance on fallbacks. Duplicating small amounts of code or factoring out shared portions can simplify type inference, improve control over overload resolution and reduce compilation times.

  Provided all required overloads are implemented, this decision is transparent to users. Missing overloads should be considered bugs. Specialized implementations may also provide performance benefits.

- Exercise care when defining overloads for interfaces. An overload may be appropriate for an explicit interface type without being appropriate as a fallback for every type implementing that interface.

  For example, an explicit `seq<_>` instance supports `>>=`, but arbitrary implementations of `IEnumerable<_>` should not automatically acquire that overload, since they are not necessarily monads. For operations such as `skip`, using `seq<_>` as a fallback is appropriate.

- When introducing abstractions, consider using established operators as static members, especially when corresponding generic global operators already exist.

  For example, since `>>=` exists as a global operator, it can also serve as the static member convention for monadic bind, rather than requiring a member named `bind`.

  This has two advantages:

  - The operator can be used directly on the type without depending on F#+.
  - Third-party types that already implement the operator are more likely to satisfy the abstraction without additional adaptations.
