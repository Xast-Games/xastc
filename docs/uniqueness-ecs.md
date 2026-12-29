# Uniqueness: ECS resources and systems

How resources such as the console, and systems, fit the ownership model. Section numbers such as 2.3 refer to [uniqueness.md](uniqueness.md); numbers such as P7 refer to the problems in [uniqueness-questions.md](uniqueness-questions.md) (P1-P15, P17), [uniqueness-ecs.md](uniqueness-ecs.md) (P16) and [uniqueness-std.md](uniqueness-std.md) (P18, P19).

## P16. ECS resources and the old effect list

**Problem.** Systems should not return heterogeneous effect lists such as `((compA, compB), List Effect)`.

**Solution.** Resources are non-copyable values, passed explicitly and written through the result. In a system, each `#( … )` is a query group (one entity), and resources follow after `with`:

```haskell
@Singleton extern type CommandBuffer;
@Singleton @Permanent type Console = Console;           -- exported without its constructor
@Singleton type Gravity = Gravity Float;
fn spawn   (Components, *CommandBuffer) -> *CommandBuffer;
fn pending (CommandBuffer) -> Int;                        -- a read

system Move #(Pos, Vel), #(Camera) with *Console, Gravity -> (
    Pos,          -- group 1: Pos is written, Vel is read
    (),           -- group 2: Camera is only read
    Console       -- the new value of the resource
);
```

- **Components** carry no `*`: a component is written if it is in the result and read otherwise.
- **A written component is an implicit `*T` parameter**, and its slot in the result is the hand-back (2.3). If the slot is one of the forms of 2.3 (the component itself, a record update of it, a refill), the system is compiled in place, as a write through the pointer to the component. Any other value in the slot, such as a fresh `Pos 0 0`, is assigned to the slot. That is not an error, as it would be for `-> *T` in a function: the storage belongs to the ECS and nobody holds another name for it, so replacing the value creates no second name. The mode changes the cost, never the meaning. For now the writes go after the body: a record of the slot writes only the fields that changed, and the component itself writes nothing. [implemented]
- **The result** is a tuple: one slot per query group, in order, then one slot per `*R`. A slot holds the components its group writes (a tuple if several), or `()` for none. A slot carries no `*`, as a component does not: it is always a write to the storage of the ECS. Each slot may have a `--` comment. A tuple of one slot is the slot itself, so a system with one group and no `*R` keeps the current form: `system Move #(Pos, Velocity) -> Pos;`. After them come the singletons the system creates, which it does not take after `with`: `system Setup -> Counter;` creates `Counter`, or replaces it (app.md, section 7).
- **Resources** after `with` keep `*`: `*R` is a write and a bare `R` a read. A resource type must be `@Singleton`; otherwise it is a compile error.
- **A written resource is like a written component.** Its slot is the new value of the resource: one of the forms of 2.3 is compiled in place, and any other value, such as a fresh `Gravity 9.8`, is assigned. The storage belongs to the ECS, so replacing the value creates no second name. [decided]
- The slot of `*R` **must hold a value**. If the body consumes the resource (`finish builder`), that step is fine, but the result then asks for a value that is gone: the use-after-move error of P6, at the result.
- A system may create its own local non-copyable values and consume them (a `*File` opened and closed within one run).
- **A resource that must not be forged**, such as `Console`, is protected by its module, not by the system: Std exports the type without its constructor (`exports { Console, printInt }`), so no other module can write `Console`. A system may still put a fresh value of any other resource into its slot. [decided]
- The signature tells read from write: two systems that only read a resource do not conflict, so they can run in parallel; any `*R` conflicts with every other user of `R`.
- **Overlapping groups.** If the components of one query group are all contained in another group, every entity that matches the larger group also matches the smaller one, so two groups can denote the same entity. That is a compile error: `#(A), #(A)` or `#(A, B), #(A)`. Tell the groups apart with tags: `#(Tag1, A), #(Tag2, A)`. An entity that carries both tags still matches both groups; that case cannot be seen at compile time and is the programmer's responsibility.
- **Writes in a multi-group system.** A system with several query groups runs over their combinations, so a written component of one group can be written once per entity of another group (each `Enemy`'s `Transform` once per `Player`). That is the programmer's responsibility, but `@Parallel` on a system with several groups that writes any of them is an error, since such writes could race.
