# Memory management in Xast

**Status:** design draft. Nothing here is implemented yet.
**See also:** [uniqueness.md](uniqueness.md), which defines ownership, moves and clones.

Each item is marked:

- **[decided]**: agreed in the design discussion.
- **[proposed]**: follows from the decided parts, not yet confirmed.
- **[open]**: needs a decision before it can be built.

## 1. What is decided

- **No garbage collector.** [decided]
- **Static ownership.** Every heap value has exactly one owner at any point, and the compiler knows it from liveness. There are no run-time counters in ordinary values. [decided] The only counters are in the environment of a lambda that is kept (below) and, if it is added, in the opt-in `Shared` (section 6). [decided]
- **Freeing at the last use** of the owner; `@Drop(fn)` for opaque types that own memory (section 4). [decided]
- **Two kinds of lambda.** A lambda that is only called, or given to a read parameter, borrows: its environment is on the stack and captures are reads. A lambda that is kept (returned, stored, or given to a `*` parameter) owns its environment, which is allocated through `Std.Alloc`; a capture is then a move or a clone (`uniqueness.md`, 2.7). A function parameter is kept only if it is declared `*`. [decided]
- **The environment of a kept lambda is counted.** It never changes, since a body only reads its captures, so copying the function adds one to a counter, and the last copy frees the environment. [decided]
- **Memory for indirection comes from `Std.Alloc`.** Whatever creates a pointer (a recursive type, mutually recursive types) allocates and frees through `Std.Alloc` (section 4), never through an allocator private to the backend. [decided]
- **The compiler inserts the pointer for recursive types**; nothing is added to the source (section 8). [decided]
- **Std collections are built in Xast on `Std.Alloc`**, with the unsafe code only in the bottom layer; `String` is a `Vec Byte` (section 9). [decided]

## 2. The idea: one owner

Because two live names never share storage (`uniqueness.md`, 2.2), every heap value has one owner: a name, or a part of a value another name owns. A "count" would always be 0 or 1, so none is kept. The earlier idea of static reference counting collapses into static ownership.

The consequences are the ones Rust gets from ownership: freeing at a known point, in-place mutation, and no work at run time for tracking who holds what. Unlike Rust, there are no lifetimes and no borrow checker, because nothing can store or return a reference.

## 3. What ownership is used for

| Use | What it does | Status |
|---|---|---|
| **Freeing** | Free the storage at the last use of its owner | decided |
| **Memory reuse** | A cell that dies is reused for a new value of the same layout | proposed, later |
| **In-place mutation** | A `*` parameter owns its argument and mutates it | decided, in `uniqueness.md` |
| **Stack allocation** | A value that never escapes does not need the heap | open, later |
| **Parallel safety** | No two names share storage, so two systems cannot write the same value; values that are only read can be read concurrently | proposed |
| **No cycles** | Values are trees of owned parts, so they cannot form cycles. `RawPtr` can break this, and it is outside the model | proposed |

## 4. Freeing [decided]

At the last use of a name, its storage is freed there unless ownership is handed on (a move, a `*` argument, a return).

```haskell
let v = newVec,
let n = len v,         -- last use of v: it is freed right after this call
in n
```

- Branches may free in different places: each arm frees what dies in it.
- A record whose fields were partly moved out frees the rest of its fields when the record dies. Only a type without `@Drop` can be partly moved: `@Drop` needs all fields `@Pod`, and a `@Pod` field is copied, never moved. [decided]

**Where the frees go** [proposed]. The analysis and the lowering share the work, and nothing is decided at run time (no drop flags):

- The analysis records where an owned variable dies: after the call, `match` or `let` value that holds its last use on this path (a borrowed argument must outlive the call), and at the start of an arm that does not use it while another arm does. A variable that is never used dies where it is bound.
- The lowering walks forward and keeps, for every variable, the paths moved out of it so far (from the `Move` decisions; a record update fills its updated fields again). At a death it frees the variable except those paths.
- At a join, an arm that moved fewer paths than another frees the difference at its end. Those parts are dead after the join, otherwise the move would have been a clone.
- A part that is never used is freed with the rest at the death of the variable, not at its own last use. That is later than necessary, and it is the price of one death point per variable.
- A **type that owns memory** through a `RawPtr` declares its destructor with `@Drop(fn)`, and the compiler calls it at the last use. Such a type is copied only by the function named in `@Copyable(fn)` (`uniqueness.md`, 2.5):

```haskell
@Drop(dropVec) @Copyable(cloneVec)
type Vec a = Vec { data : RawPtr, len : USize, cap : USize };

fn dropVec (*Vec a) -> ();
```

- **ECS components** are owned by the ECS storage, not by a name, so they are not dropped at a last use. They are dropped where the program removes them: `removeComponent` and `removeEntity`, which take the `*Commands` (`app.md`, 6). The ECS is part of the memory model. [decided] Entities can also disappear without such a call (a cascading delete, the end of the world); Flecs calls a per-component destructor hook in every such case, so `@Drop` will likely be registered as that hook. [proposed]
- A **non-copyable type without `@Drop`** is forgotten at its last use: the compiler frees its fields, and an `extern` type is abandoned as it is. A type that owns a resource (a file) declares `@Drop` for it (`uniqueness.md` 2.5). [decided]
- The free itself is an `Std.Alloc` call.

**`Std.Alloc`.** `RawPtr` is an untyped pointer, and offsets are in bytes. It is `@Pod`: copying it copies the address, which is harmless because a pointer alone owns nothing. Ownership belongs to the type that holds it and declares `@Drop`. The compiler provides the intrinsics of `Std.Alloc` (`nullPtr`, `isNullPtr`, `alloc`, `realloc`, `free`, `ptrRead`, `ptrWrite`, `ptrOffset`, `ptrCopy`, `ptrMove`) plus `sizeOf`. `sizeOf` takes a value only as a witness for its type: `sizeOf x` is the size of the type of `x`. All of them are unsafe and outside this model.

## 5. Reuse [proposed, later]

When a `match` takes apart a value it owns and that dies there, and builds a new value of the same layout, the old cell becomes the new one with no allocation. Ownership makes this always valid, with nothing to check at run time:

```haskell
fn mapOpt (fn(a) -> b, *Option a) -> Option b;
fn mapOpt f opt = match opt with
    Some x -> Some (f x),     -- the old `Some` cell is reused when a and b have the same layout
    _      -> None;
```

The same applies to `map` and `filter` over a container, record updates and string concatenation.

## 6. Sharing without copying [open]

With one owner per value, giving the same large immutable structure to many holders costs a copy each. Rust has `Rc` and `Arc` for this; Xast has nothing yet. The principled answer is an **opt-in** library type, `Shared a`, built on `Std.Alloc`:

- the counter exists only in values of that type, so everything else stays free of counting;
- it is immutable inside; making a mutable copy is explicit and copies unless the count is 1;
- persistent data structures (which share nodes) would be built on it.

The environment of a kept lambda is the same mechanism, built into function values (`uniqueness.md`, 2.7). The questions are whether it needs an atomic counter for use across threads, and how it fits the ownership rules (a `Shared a` is cloned by incrementing). Decide together with persistent data structures. Nothing else in this document depends on it.

## 7. Where the cost shows up

| Situation | Cost |
|---|---|
| a name used twice, copyable type | one clone, in the clones section of `--report-costs` |
| a name used twice, non-copyable type | a compile error |
| a read-only alias `let b = a` while `a` is used later | one clone that a later optimization may remove (`uniqueness-questions.md`, P17) |
| a constructor with a boxed field | one allocation, in the allocations section of `--report-costs` |
| several holders of one large value | a copy each, until the opt-in shared type exists |

## 8. Recursive types [decided]

`type List a = Cons a (List a) | Nil` has no pointer in its signature, and a type that contains itself by value has infinite size. **The compiler inserts the pointer**, and allocates and frees the nodes through `Std.Alloc` (section 1). The source is unchanged.

**Which fields.** A field is indirect exactly when its type is in the same strongly connected component of the type graph as the type that declares it. The rule is local and does not depend on the order of fields or declarations. It is applied to concrete types, after monomorphization, so a cycle that goes through a type parameter is found too (`type Tree a = Node a (List (Tree a))`). For mutual recursion it may box more than the minimum, both `A.b` and `B.a`, which is the price of a rule that cannot change when code is reordered.

**Ownership.** A boxed child is owned by its parent: copying the parent copies the nodes (`@Copyable` needs the boxed type to be copyable), and freeing the parent frees them, with the compiler generating that code.

**Freeing deep values.** [decided] The generated code frees every field except the last recursive one, then the node itself, and then frees that last field with a tail call. So a list, or a chain of environments of kept lambdas (each holds the previous one; the last captured function is the last field), is freed in constant stack. A tree whose other children are deep, for example one that only grows to the left, still recurses once per level there. For such a type there are two ways. Keep the nodes in a `Vec` and refer to them by index, `type Tree = Tree { nodes : Vec Node, root : Option USize }`: there is no recursive type and no unsafe code, and `Vec` frees its buffer in a loop. Or write the type over `RawPtr` with its own `@Drop(fn)`, as `Vec` is (section 4), and free the nodes by rotation, without a stack: while a node has a left child, rotate that child up, otherwise free the node and go right, all in tail calls. `@Drop(fn)` is allowed only on a type whose fields are all `@Pod`, so the compiler has no fields of its own to free after `fn`. [decided]

**Visibility and modes.** By default the allocation is implicit, so it is reported, as clones are: the allocations section of `--report-costs` lists which fields are boxed and therefore which constructors allocate (`uniqueness-questions.md`, P14). A package can instead require the annotation: with `explicit_boxing = true` in the `[dataflow]` table of its `xast.toml`, every field the rule boxes must be marked `boxed`, and a missing mark is an error; in the default mode `boxed` is allowed but redundant. Both modes produce the same layout. See `uniqueness.md`, 2.6.

A type with no constructor that avoids the recursion (`type Bad = Bad Bad`) has no finite value, and is an error.

Not chosen: an explicit `Box` type (construction and patterns would have to wrap and unwrap). The marker on the field exists, but only as the optional `boxed` keyword of the explicit mode.

## 9. Std collections [decided]

**Which.** Std provides the sequences that cover most uses; maps, sets and queues come later.

| Type | Storage | Good for |
|---|---|---|
| `Vec a` | one contiguous, growable buffer | the default: building data, loops, indexing, appending |
| `RRB a` | a relaxed radix balanced tree | concatenation, splitting, slicing and insertion in O(log n) |
| `ChunkedVec a` | contiguous blocks | large data with localized writes, such as voxel chunks |
| `String` | a `Vec Byte` holding UTF-8 | text |

All of them are concatenative, so `<>` works on them (`uniqueness-std.md`, P18). With one owner per value they are changed in place by their owner; there is no separate mutable variant. Cheap snapshots of `RRB` and `ChunkedVec`, which share nodes or chunks, wait for the shared type (section 6); until then a clone copies.

**Layers.** Unsafe code stays at the bottom:

1. `Std.Alloc`: raw memory, unsafe.
2. `Vec`: a buffer of initialized elements, with `@Drop` and `@Copyable(fn)` written by hand.
3. `String`, the nodes of `RRB`, the chunks of `ChunkedVec`: built from `Vec`, so they get its destructor and its copy without writing their own.

**Hiding.** `Std.Vec` exports `Vec` without its constructor and fields: `exports { Vec, push, get, len }`. Other modules can name the type and call its functions, but cannot build it, match on it, or read `data`, `len` and `cap`. Export lists follow Haskell: `Option(..)` exports every constructor and field, `Player(Player, name)` only those, and a bare `Vec` none of them. A field is visible outside its module only if that module exports it. [implemented]

**Helpers.** Two Std intrinsics give what the collections need about their element type. The `Vec a` argument is only a witness for `a`, so they work on an empty vector too, and `@CompileTime` makes their result a constant per instance:

```haskell
@Intrinsic @CompileTime @Inline
extern fn elemSize (Vec a) -> USize;    -- the size of one element

@Intrinsic @CompileTime @Inline
extern fn isPod (Vec a) -> Bool;        -- whether elements are copied bit by bit
```

**`Vec` layout.** Three words, `{ data, len, cap }`, with the elements on the heap, as in Rust. Only the first `len` slots are initialized. When it is full, the capacity doubles (0 → 4 → 8 → 16 → …), so pushing n elements costs O(n) in total. `grow` takes the vector with `*`, so `realloc` may extend the buffer in place: nobody else can hold a pointer to it.

```haskell
fn push (a, *Vec a) -> *Vec a;
fn push x v =
    let room = if v.len == v.cap then grow v else v,
    let _ = ptrWrite room.data (room.len * elemSize room) x
    in room { len = room.len + 1 };

fn grow (*Vec a) -> *Vec a;
fn grow v =
    let newCap = if v.cap == 0 then 4 else v.cap * 2
    in v { data = realloc v.data (newCap * elemSize v), cap = newCap };
```

**Drop and copy.** `dropVec` drops each element, then frees the buffer. `cloneVec` allocates `len` slots and copies the bytes in one go when the element type is `@Pod`; otherwise it copies each element with its own copy, which is what makes `Vec (Vec Int)` correct:

```haskell
fn cloneVec (Vec a) -> Vec a;
fn cloneVec v =
    let target = Vec { data = alloc (v.len * elemSize v), len = 0, cap = v.len }
    in if isPod v                 -- known per instance after monomorphization
        then copyBytes v target
        else cloneEach 0 v target;

fn cloneEach (USize, Vec a, *Vec a) -> *Vec a;
fn cloneEach i source target =
    if i == source.len then target
    else cloneEach (i + 1) source (push (copy (at i source)) target);
```

**`String`.** A record over `Vec Byte` with no `@Drop` of its own: the field is dropped and copied by `Vec`'s functions, so `String` derives `@Copyable` like any record. Appending reuses the left buffer:

```haskell
@Copyable type String = String { bytes : Vec Byte };

fn appendString (*String, String) -> String;
fn appendString left right = left { bytes = append left.bytes right.bytes };
```

## 10. Open questions

1. **The opt-in shared type** (section 6), together with persistent data structures and cheap snapshots of `RRB` and `ChunkedVec`.
2. **Arena or region allocation**, and stack allocation of values that never escape.
3. **Cycles through `RawPtr`**: it is unsafe, outside this model, and the one way to create them.

## 11. Plan

1. The ownership analysis in `uniqueness-implementation.md` (its step 3).
2. Define the `Std.Alloc` intrinsics in the compiler (`nullPtr`, `isNullPtr`, `alloc`, `realloc`, `free`, `ptrRead`, `ptrWrite`, `ptrOffset`, `ptrCopy`, `ptrMove`) and `sizeOf`.
3. Check `@Drop(fn)` on types: allowed only when all fields are `@Pod` (parsing is done).
4. Insert frees after the analysis (section 4, "Where the frees go"): death points in the analysis, moved paths and joins in the lowering; generated code for types defined in Xast, the `@Drop` function for opaque types.
5. Box recursive fields by the rule in section 8, in the layout of type definitions, and report types with no finite value as errors.
6. The allocations section of `--report-costs`.
7. Reuse of dead cells.
8. The opt-in shared type, with persistent data structures.
9. `Vec`, `String` over `Vec Byte`, then `RRB` and `ChunkedVec` (section 9), after `@Drop`, `@Copyable(fn)` and the `Std.Alloc` intrinsics.
10. Lambdas (`uniqueness-implementation.md`, step 13): the environment of a kept lambda is allocated through `Std.Alloc`, with a counter and a drop function that frees a chain of environments in constant stack (section 8).
