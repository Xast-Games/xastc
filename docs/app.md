# Applications: pipelines, systems and the generated `main`

**Status:** design. The loop over the entities of a table, the registration in Flecs and the first standalone program (section 8) are implemented; the rest is not.
**See also:** [uniqueness-ecs.md](uniqueness-ecs.md), which defines resources and systems in the ownership model.

Each item is marked:

- **[decided]**: agreed in the design discussion.
- **[proposed]**: follows from the decided parts, not yet confirmed.
- **[open]**: needs a decision before it can be built.

## 1. Two kinds of output

A Xast program has no `fn main`. It is a set of systems, and something outside it runs them. [decided]

- **A library** (`.so`): exports its systems and the pipelines they belong to. The host, such as XastGE, adds them to its scheduler as one unit. [decided]
- **A standalone program**: `xast.toml` describes the pipelines (section 2), and the compiler generates `int main()`. It creates the world, registers the components and the systems, and runs the pipelines until the program stops. The resources are created by the systems of a `"once"` pipeline (section 7). [decided]

Both read the same description, so a program can be built either way. [proposed]

## 2. The `[app]` table [decided]

`xast.toml` describes only the pipelines. A system names its pipeline in the code with `@Pipeline`, or is in the default one, so the code is the one place that says which system runs where. [implemented]

```toml
[app]
workers          = 4                 # threads of the scheduler
default-pipeline = "Update"          # of the systems without @Pipeline

[[app.pipeline]]
name = "Setup"
run  = "once"

[[app.pipeline]]
name = "Update"
run  = "every-frame"

[[app.pipeline]]
name  = "Physics"
run   = { fixed = 60 }
after = "Update"

[[app.pipeline]]
name     = "Render"
run      = "every-frame"
after    = "Physics"
schedule = "sequential"
thread   = "main"

[[app.pipeline]]
name = "Shutdown"
run  = "at-exit"

[app.stop]
frames = 100                         # at most this many frames, for tests
```

```
@Pipeline(Setup)
system SpawnShapes ...

system Move ...                      -- in Update, the default
system Collide ...                   -- after Move, as it is written after it

@Pipeline(Render)
system DrawWorld ...
```

A pipeline:

| Key | Meaning |
|---|---|
| `name` | What `@Pipeline` names, e.g. `Update`, and what other pipelines refer to in `after`. |
| `run` | `"once"` before the first frame, `"every-frame"`, `{ fixed = N }` for N steps a second with an accumulated time, or `"at-exit"` after the last frame. |
| `after` | The pipeline runs after this one in each frame. Without it, pipelines run in the order of the file. |
| `schedule` | `"parallel"` (the default) or `"sequential"`. |
| `thread` | `"main"`: the thread that owns the window and the GPU context. Graphics APIs such as OpenGL and Raylib accept calls only from it. It implies `"sequential"`. |

A library lists its pipelines in `[api] pipelines`, for its host. [proposed]

The order of the systems of a pipeline: [implemented]

- in a module, the order they are written in;
- between modules, a module after the modules it imports, otherwise in the order of `[project] modules`;
- `@After(System)` for an order that the two rules above do not give, such as a system of a module that does not import the other. [proposed]

The order matters only for systems that conflict over data. In a parallel pipeline the compiler finds the systems that may run together, because it knows what each one reads and writes (`#(Pos, Velocity) -> Pos`, `with *Console`), and keeps the order only between those that conflict. [decided]

Parallelism is a proof of the compiler, never a promise of the author: a pipeline gets no `parallel = true` for a single system, and two conflicting systems are never run together. [decided] An explicit check that a set of systems runs in parallel, an error when they conflict, is the `@Parallel` check of [uniqueness-implementation.md](uniqueness-implementation.md), step 9. [proposed]

The stop: the resource `Quit { code : Int }` of `Std.ControlFlow` ends the loop before the next frame once a system creates it (section 7), and `main` returns its `code`. `frames` ends the loop after a number of frames. The `at-exit` pipelines run after either. [implemented]

- `Quit` is in Std, not named in `xast.toml`, so a library can end the program too, e.g. when its window is closed.
- `main` looks for `Quit` only if a system creates it. It looks before each frame, so a `"once"` system that creates it runs no frame at all.
- A system creates it under a condition through an `Option` slot: `-> Option Quit` with `Some (Quit 0)` or `None` (section 7). One that takes it, `with *Quit -> Option Quit`, can cancel it with `None`.
- A positional `Quit 0` builds the record as well as `Quit { code = 0 }`.

## 3. Tags, resources and components in Flecs [decided]

A type of zero size has no C type, so Flecs can hold it only as a tag. Its kind comes from its modifier, not from its size:

| Xast | Flecs | Created by | Used as |
|---|---|---|---|
| `@Tag type Enemy = Enemy;` | `ECS_TAG` | adding it to an entity | a marker of entities |
| `@Resource type Quit = Quit;` | `ECS_TAG` with the `EcsSingleton` trait | a system whose result has it (section 7) | a resource `with Quit`, one per world |
| `@Resource @Permanent type Console = Console;` | nothing | nobody: it always exists | a resource `with *Console` that orders effects |
| `@Resource type Time = Time { dt : Float };` | `ECS_COMPONENT` with the `EcsSingleton` trait | a system whose result has it (section 7) | a resource with data |
| a type with fields, no modifier | `ECS_COMPONENT` | `spawn` | a component of entities |

- Both `@Tag` and `@Resource` on one type is an error. In Flecs a singleton tag is a tag, but in Xast they are different things: a marker of many entities and the one resource of a world.
- A zero-sized type used as a component or a resource without either modifier is an error, with the hint: add `@Tag` for a marker of entities, or `@Resource` for a resource.
- `@Permanent` marks a resource that is never removed, such as `Console`. It is allowed only on a zero-sized `@Resource`; on a type with fields, or without `@Resource`, it is an error. Such a value has no bytes, so nothing creates it, in a standalone program or in a library: the query of a system gets no term for it, and the type exists only for the compiler, which orders the systems by it. A library still exports which of its systems write it, so that the host does not run them together. [decided]
- A resource that only Std may create, such as `Console`, is exported without its constructor (`exports { Console, printInt }`), so another module cannot forge it by writing `Console`. [implemented in `Std.Console`]
- A resource used as a component of an entity is an error. Flecs 4.1 rejects it too, at run time: the `EcsSingleton` trait allows a singleton only on itself (`CONSTRAINT_VIOLATED`).

A system names a resource in its query as an ordinary term. Flecs calls it a singleton. The trait makes Flecs match it on the singleton entity; the `$` syntax of older versions is removed in Flecs 4.1. A tag has no data, so the system reads no field for it: the term only requires the resource to exist.

The checks of the modifiers and of system signatures are implemented (`SemAnalyzer/Declare.hs`, `SemAnalyzer/Systems.hs`), and so is the registration below. `@Permanent` is implemented too: its check is in `SemAnalyzer/Declare.hs`, and its resource gets no binding in the lowering, so the system has no term for it and the registration declares nothing for it.

**Registration** [implemented]. The compiler writes `xast_register.h` with one function, `void xast_register(ecs_world_t* world)`, which the host or the generated `main` calls once:

- the id of each type is declared once (`ECS_COMPONENT_DECLARE`, or `ECS_TAG_DECLARE` for a type without data) and defined in the function;
- each resource gets the `EcsSingleton` trait;
- each system is registered with one term per binding, in the order of the signature: the components of its group, then its resources. After them come terms without a source, which only tell Flecs what the system uses and what its commands change: its resources, then the resources it creates or removes and the components it spawns, also in the functions it calls. Flecs then applies the commands before the next system that uses what they change, not at the end of the frame. [implemented]
- For now every system runs in the phase of every frame (`EcsOnUpdate`), in the order of registration, until the pipelines of `[app]` place them.

## 4. A system in C

Flecs calls a system once per table, the group of entities with the same components, and `ecs_field` gives an array with an element for each entity of the table. The generated function takes the arrays once and loops over the entities: [decided, implemented]

```c
void Main_Step(ecs_iter_t* it) {
    Main_Pos* _f0 = ecs_field(it, Main_Pos, 0);
    Main_Velocity* _f1 = ecs_field(it, Main_Velocity, 1);
    for (int32_t i = 0; i < (*it).count; i++) {
        Main_Pos* _b0 = _f0 + i;
        Main_Velocity* _b1 = _f1 + i;
        ...
        *_b0 = result;
    }
}
```

A resource has one value, not an array: its pointer is taken before the loop and is the same for every entity. A query of resources only is called once with a count of 0, so such a system has no loop. [implemented]

The result writes its slots: one write goes straight to its binding; otherwise the result is computed first, and each written component and `*R` resource is read out of it and stored to its binding. A zero-sized resource such as `Console` has nothing to store. [implemented]

## 5. Output to the console [proposed]

`print` functions take `*Console` and hand it back, so they never run in parallel and keep their order. `Console` is a `@Permanent` resource (section 3): it orders the effects, and the text goes to the buffer of `stdout`. The generated `main` makes that buffer large (`setvbuf`) and flushes it once at the end of each frame, so a frame waits for the terminal at most once. A thread of the host that writes the buffer out would remove that wait too, without a change in Xast.

The first function is `printInt (Int, *Console) -> *Console`, an intrinsic of `Std.Console`: the console has no bytes, so only the number is passed. [implemented] `print` with a `String` needs string literals; the large buffer and the flush per frame come with the generated `main`.

## 6. Spawning entities

`Commands` of `Std.Ecs` is what a running system does to the world. A system takes it after `with` and hands it back in its slot, like any `*R`:

```
system Populate with *Commands -> Commands;
system Populate with commands =
   let (first, _) = spawn (Pos 0, Vel 1) commands,
   let (second, _) = spawn (Pos 100, Vel 5, Loud) first
   in second;
```

- `spawn (a, *Commands) -> (*Commands, Entity)` creates an entity with the component `a`, or with each component of a tuple `(a, b, c)`, and returns it. The lowerer turns it into one instruction over `ecs_new`, `ecs_set_id` for a component and `ecs_add_id` for a tag, so no type of a set of components is needed. A component that is only spawned is registered too. [implemented]
- **What `Commands` is.** Inside a Flecs system, `it->world` is a stage: `ecs_new` and `ecs_set_id` through it go to a queue, which Flecs applies at the next point of synchronization, and `ecs_new` returns the id of the entity at once. So `Commands` is a pointer to that stage, `@Resource extern type Commands`. In a system it has no term in the query and no binding; its value is `(*it).world`, and a function that takes `*Commands` gets the stage as a parameter. Nothing global holds it. [implemented]
- **Every system has its own.** The stages of Flecs are per thread, so systems that spawn can run in parallel. `*Commands` therefore conflicts with nothing and orders no systems, unlike `*Console`; the `*` and the slot only order the commands inside one system. [decided]
- **The order of the commands.** The commands of all systems take effect as if the systems ran one after another, in the order they are written (section 2). Today they do run in sequence, through one stage. When systems run in parallel, their queues will be merged in that order, not in the order of the threads, so the result does not depend on the schedule. [decided]
- **Commands on an entity that is gone.** Despawning an entity that is already despawned does nothing, and so does any other command on it: Flecs drops such commands when it applies the queue. So two systems that despawn the same entity agree. Only two writes of the same component of the same entity depend on the order, which is the order of the systems. [decided]
- `Commands` cannot be kept after the system, e.g. in a component, as the stage is gone on the next frame. Uniqueness forbids it: the slot of `*Commands` must hold it, so it cannot also be moved elsewhere (`uniqueness-ecs.md`, P16). It is exported without a constructor, so it cannot be forged. [decided]
- **What can be spawned.** `spawn (bundle, *Commands) -> (*Commands, Entity)`: `bundle` is an internal kind, like `number`. A bundle is a declared type with the role of a component, not a resource, and with data unless it is a `@Tag`; or a flat tuple of such types, each written once. A generic helper writes the kind in its signature, `fn spawnAt (bundle, *Commands) -> *Commands`, and each of its instances is checked. [implemented]
- **The entity of a group.** `Entity` in a group, `#(Entity, Health)`, is not a term: its value is the entity of the loop, `it->entities[i]`. It is only read, so it is never written in a slot. [implemented]
- **Despawning.** `despawn (Entity, *Commands) -> *Commands` deletes an entity with all its components, through the stage as `spawn`: one instruction over `ecs_delete`, whose result is the same commands. The commands come last, so `commands |> despawn a |> despawn b` works. [implemented]
- **When the commands take effect.** Flecs applies the queue of the stage at a merge, and it puts a merge before a system only where a term tells it that an earlier system changed what this one reads. So the compiler adds terms without a source (`.src.id = EcsIsEntity`), which match nothing and only tell Flecs what the system uses and changes. [implemented]
  - Each component a system reads is `EcsIn`; each component it spawns, and each resource it creates, writes or removes, is `EcsOut`. A spawn or a despawn is found in the system and in every function it calls. The `EcsIn` terms come first: an `EcsOut` before them would make the system wait for itself, and Flecs aborts.
  - A despawned entity loses every component it has, which the compiler does not know. So a system that despawns gets `{ .id = EcsWildcard, .src.id = EcsIsEntity, .inout = EcsOut }`. A write to the wildcard is a barrier in Flecs, "any component may have changed", so the next system that reads anything starts after a merge and no longer sees the entity.
  - The barrier is coarse: there is one merge after a system that despawns, even when the next one reads other components. Without it the entity would stay until the merge at the end of the frame.
- **Adding.** `insert (bundle, Entity, *Commands) -> *Commands`, through the stage as `spawn`, e.g. `commands |> despawn e |> insert Burning other`. A system adds or removes the components of its own entity through its mode instead (section 6.1). Removing a component from another entity needs a type as an argument, which the language does not have yet. [decided]

### 6.1 The mode of a system [decided]

`@Mode(...)` on a system says what its result does to the components of its entity:

| Mode | A component of the group not returned | A component returned but not in the group | `Option C` in the slot |
|---|---|---|---|
| `Strict` | an error | an error | an error |
| `Safe`, the default | stays as it is | a warning, and nothing is written | an error |
| `Dynamic` | removed, tags too | added to the entity | `Some c` writes it, `None` removes it |

```
@Mode(Dynamic)
system Extinguish #(Pos, Burning, Wet) -> (Pos, Option Burning, Wet);
system Extinguish pos burning wet = (pos, None, wet);
```

- The rules are simple on purpose: in `Dynamic` the result is the whole entity, so whatever is not returned is removed, a tag or a component only read included.
- A component of its own entity is removed by `None` only, so no type is passed as an argument.
- Adding and removing go through the stage, so they take effect after the system, and the entity moves to another table then; the loop is not disturbed. The registration marks these components as written (section 3).
- Removal is safe here, unlike that of a resource in a system with a group (section 7): each entity removes only its own component, and no later entity uses it.
- **An entity without components does not exist.** When a `Dynamic` system leaves its entity with no component, the entity is despawned instead. Flecs would keep it in its root table, the archetype without components, which no query matches, so nothing could find it again and it would leak. The compiler cannot see this, as the entity may have components outside the query, so it is decided while the system runs: the type of the table, all the components of its entities, is counted once per table, and an entity is despawned when that count, less what it removes, plus what it adds, is zero. A command queued for it by another system is then dropped, as any command on an entity that is gone (section 6). [decided]

## 7. Creating and removing a resource

A system creates a resource through its result: a resource that is not taken after `with` but is in the result, after every other slot, is created, or replaced if the world has one already. There is no `[app.resources]`: a `"once"` pipeline creates what the program needs. [implemented]

Either slot may be `Option R`. What `None` does depends on whether the system holds the resource, not on its type: [implemented]

| Signature | `Some r` | `None` |
|---|---|---|
| `with *R -> Option R` | hands `r` back | removes the resource |
| `-> Option R`, `R` not taken | creates or replaces it | nothing |

A system can remove only what it holds, so `None` of a created resource cannot remove one that another system created.

```
system Setup with *Console -> (Console, Counter);
system Setup with console = (printInt 0 console, Counter { n = 10, step = 5 });
```

- The created resources come last. A resource is never a component of a group, and one taken after `with` has its own slot, so the trailing resources that are not taken are the created ones.
- A read resource (`with Counter`) cannot be returned: its slot does not exist, and it is not created either, as it is taken.
- The system needs no term for it, so it runs whether the resource exists or not. The value is set before the next system that uses the resource, as the commands of every system are (section 3).
- A `@Permanent` resource always exists, so returning it creates nothing.

A system removes a resource through its result slot, so no type is passed as an argument. The slot of a `*R` may be `Option R`: `Some r` hands the resource back, and `None` removes it. [implemented]

```
system Cleanup with *Gravity -> Option Gravity;
system Cleanup gravity = if gravity.g == 0 then None else Some gravity;
```

- The type is already written in the signature (`with *Gravity`), so there is no `removeResource` and no syntax for a type argument.
- A read resource (`with Gravity`) has no slot, so a system that only reads it cannot remove it.
- The removal takes effect before the next system that uses the resource, as the commands of every system do (section 3).
- A system whose resource does not exist does not run: Flecs matches no singleton for its term.

A system with a query group cannot remove a resource: an `Option` in the slot of its `*R` is an error. The removal waits until the system ends, so the entities after the one that returned `None` would still use the resource, and their changes to it would be lost. Such a system creates a resource without data as a mark, and a system without a group removes both: [implemented]

```
@Resource
type Exhausted = Exhausted;

system Spend #(Pos) with *Budget -> (Budget, Option Exhausted);
system Spend pos with budget =
   (budget { n = budget.n + pos.x }, thenSome Exhausted (pos.x == 3));

system Drop with *Budget, *Exhausted -> (Option Budget, Option Exhausted);
system Drop with budget exhausted = (None, None);
```

- A system with a group may create a resource: each entity that returns `Some` replaces it, so the last one wins. A mark without data is the same whoever creates it, so for it the order does not matter. [implemented]
- Under `@Parallel` a system with a group writes no resource, created ones included, since the entities would race for it. [proposed]

A `@Permanent` resource (section 3) is never removed or created: an `Option` slot for it is an error. [implemented]

## 8. The first standalone program [implemented]

Without the scheduler of the host, the generated `main` runs the pipelines in the order of `[app]` and their systems in the order of section 2, all of them sequentially. It is linked with `flecs.c`, whose object file is kept in `build/` because it takes long to compile. A test builds an example with `frames = N`, runs it and compares its output.

What `xastc build` does for a project with `[app]`:

- `xast_register` registers the systems in the order they run. Only a system of an `"every-frame"` pipeline gets the phase of every frame; the others get no phase, and `main` runs them itself with `ecs_run`.
- `main.c` creates the world, calls `xast_register`, runs the `"once"` pipelines, which create the resources (section 7), then the frames, then the `"at-exit"` pipelines, and destroys the world. Each frame writes the buffer of `stdout` out.
- With `stop.frames` the loop runs at most that many frames; it also ends once `Quit` exists (section 2), and `main` returns its code.
- The program is `build/NAME`, after `name` of `[project]`. `--flecs DIR` (or `XAST_FLECS`) must hold `flecs.c` next to `flecs.h`.
- `xastc run` builds the program and runs it.
- A debug build (the default) keeps the checks and the debug information: `-O1 -g`. `--release` optimizes and drops them: `-O2 -DNDEBUG`. A debug build stops at an arm of a `match` that no value should reach, with its file, line and column (`XAST_UNREACHABLE`, `xast_panic`); a release build lets the C compiler drop that check. [implemented]
- Flecs is always compiled with `-O2`, but its structures depend on `NDEBUG`, so it is compiled with the `NDEBUG` of the program: `flecs-debug.o` and `flecs-release.o`. `xastc flecs` compiles both next to `flecs.c`, and the install scripts run it, so a program is only linked with them. Without them, or when `flecs.c` is newer, Flecs is compiled into `build/`, again only when `flecs.c` is newer, and `xastc` says so. A host that includes the generated headers chooses the mode by its own `NDEBUG`.

`[app]` is checked against the program:

- the pipeline of every system of the project's modules, named with `@Pipeline` or `default-pipeline`, is declared in `[app]`, and each pipeline is declared once. A system without `@Pipeline` needs `default-pipeline`.

Not supported yet: `{ fixed = N }`, `after`, `schedule`, `thread`, `workers` and `@After`. `examples/Hello` is the first such program; `examples/Countdown` removes a resource and quits with a code.
