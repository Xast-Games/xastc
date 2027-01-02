# xastc

**xastc** is an official Xast language compiler, written in Haskell, which compiles to efficient C.

## Install

```
scripts/install-linux.sh              build and install to ~/.local (--dev links Std to the repo, --uninstall removes it)
scripts\install-windows.bat           build and install to %LOCALAPPDATA%\Programs\xastc and add it to PATH
```

Building needs cabal and GHC. A program with `[app]` is linked with Flecs, which comes in `vendor/flecs` (Flecs v4.1.2, MIT) and is installed next to Std, compiled once by the install script. `--flecs DIR` or `XAST_FLECS` picks another one.

## Usage

```
xastc check [DIR]            parse and analyze the project
xastc build [DIR]            generate C and check it with a C compiler (--cc, --no-cc, --flecs, --out);
                             a project with [app] is linked into build/NAME
xastc run [DIR]              build the program of [app] and run it
  --release                  for build and run: optimize and drop the checks (default: a debug build)
xastc dump STAGE [DIR]       print one stage: parsed, desugared, kira or c  (-m MODULE)
xastc flecs                  compile Flecs next to its flecs.c, for debug and release builds (--flecs, --cc)
```

## ToDo List

- [ ] Parsing
  - [x] Modules, imports and exports
  - [x] Types: algebraic data types, enums, generics, extern types
  - [x] Functions with clauses, extern functions
  - [x] Systems and modifiers
  - [ ] Query modifiers on components: `?T`, `!T`, `$T`
  - [x] Expressions and patterns
  - [x] Reserved words, `use`, `module` and `exports` among them
  - [x] `*` marks on parameters and results in signatures
  - [x] `*` on lambda parameters
  - [ ] `copy` and `boxed` keywords

- [ ] Semantic analysis
  - [x] Declarations
  - [x] Import resolution
  - [x] Type usages and name resolution
  - [x] Type inference
    - [x] Arity of unknown functions and expected types for lambda arguments, including the marks of their parameters (`docs/type-inference.md`, 4.8)
  - [x] Match exhaustiveness and integer bounds
  - [x] Desugaring of clauses into one `match`
  - [x] Checks of `@Copyable`, `@Pod` and `@Drop`
  - [ ] `@Drop(fn)` only on a type whose fields are all `@Pod`
  - [ ] Ownership analysis (move, clone or error at each use)
    - [x] Variables, literals and constructors
    - [x] Application
    - [x] Tuples, lists and record construction
    - [x] `let`
    - [x] `if`
    - [x] `match`
    - [x] Field access, record update and liveness per field path
    - [x] Borrowing lambdas and their captures
    - [ ] Owning (kept) lambdas: the environment, `*` function parameters, the error for a lambda that must be kept
    - [x] Partial application of read parameters
    - [ ] Partial application of `*` parameters (reported as not implemented)
    - [x] Errors for a use that needs a copy of a value that cannot be copied
    - [x] Hand-back check of `*` results, for functions and lambdas
    - [ ] Hand-back check and analysis of systems
    - [ ] `CloneIf` at call sites and the requirements of generic parameters from a body (P13)
    - [ ] Loops and tail calls
    - [ ] Where a variable dies, for freeing (`docs/memory.md`, 4)
  - [ ] Query modifiers in systems
    - [ ] `?T`: an optional component; it is an optional term of the query, and the body matches it as `Option T` (`Some`, `None`)
    - [ ] `!T`: a missing component; it is a term that must not match, and it is not an argument of the body
    - [ ] `$T`: a component of the parent entity
    - [ ] Warning for `Option T` written in a query: it is a component of that type, not an optional component; hint to write `?T`
    - [ ] Errors for conflicting or repeated modifiers
  - [ ] Compile-time modes for systems (Strict, Safe, Dynamic)
  - [ ] Suggest symbols to import

- [ ] IR (KIRA)
  - [x] A-normal form
  - [x] `match` compiled to decision trees
  - [x] Monomorphization
  - [x] Erasure of zero-sized values
  - [ ] Lowering of expressions
    - [x] Literals
    - [x] Constructors
    - [x] Variables and direct calls
    - [x] `match`
    - [x] `let` with variable and wildcard patterns
    - [x] `let` with constructor and tuple patterns
    - [x] `if`
    - [x] Tuples with several elements: values, patterns in `match`, `let` and parameters, `t.0`
    - [ ] Lists
    - [ ] Records: construction, update and field access
    - [ ] Lambdas and partial application
    - [ ] Partial application desugared into lambdas (P19)
    - [x] `&&` and `||` with short-circuit (`docs/semantics.md`)
  - [ ] Lowering of definitions
    - [x] Functions whose body is a `match`
    - [x] Systems with one entity and one written component
    - [x] Writes of a system in place: only the fields that changed, no copy of the result
    - [ ] Other function bodies
    - [ ] Systems with `with`, several entities or several written components
    - [ ] Systems with `?T`, `!T` and `$T` in queries
  - [ ] Clone, drop and loop instructions

- [ ] Code generation
  - [ ] C
    - [x] Tagged unions and enums
    - [x] Constructors and field reads
    - [x] `match`
    - [x] Functions, with one header per module
    - [x] Functions and systems seen only in their translation unit; `@Inline` is a hint to inline the calls of a function
    - [x] Intrinsics
    - [x] Systems, components and tags (Flecs)
    - [x] Check of the generated C with a C compiler
    - [ ] `extern fn` without `@Intrinsic` as a call of a C function, with its prototype
    - [ ] `@Native("CName")` on `extern fn` and `extern type`: the name in C (`InitWindow`, `Color`)
    - [ ] C types by value: an extern `@Pod` type with the C name, and a record with the layout of a C struct
    - [ ] C strings for `const char*` parameters
    - [ ] A shim header for what C cannot link to by name: macros and constants (`KEY_SPACE`, `RAYWHITE`)
    - [ ] `Char`, `String`, list and tuple literals
    - [x] `error` with a literal message: print it with the location, then abort (`docs/semantics.md`, 2)
    - [ ] Messages: `$"..."` with `{expr}`, writer functions, `Message` on the stack, `print`, `@TrackCaller` (`docs/semantics.md`, 2.1)
    - [x] Debug and release builds (`--release`); a debug build stops at an unreachable arm of a `match` with its file, line and column (`docs/app.md`, 8)
    - [ ] Integer overflow: abort in debug, wrap in release; `wrapping*`, `saturating*`, `checked*` in `Std.Num`; division by zero always aborts (`docs/semantics.md`, 3)
    - [x] A system loops over every entity of a table (`docs/app.md`, 4)
    - [x] A system writes its result slots: several components of its group and its `*R` resources; a system of resources only runs once, without the loop
    - [x] A system creates or replaces a resource it returns without taking it (`system Setup -> Counter;`, `docs/app.md`, 7)
    - [x] `Option` slots: `with *R -> Option R` removes the resource with `None`, `-> Option R` creates it only with `Some` (`docs/app.md`, 7)
    - [x] Registering Flecs components, tags, resources and systems: `xast_register` (`docs/app.md`, 3)
    - [x] Running a world: the generated `main` and the pipelines of `[app]`, run in sequence (`docs/app.md`, 8)
    - [x] `@Tag` and `@Resource` as Flecs tags and singletons, with their errors (`docs/app.md`, 3)
    - [x] `@Permanent` zero-sized resources such as `Console`: no term and nothing in Flecs (`docs/app.md`, 3)
    - [x] `spawn (a, *Commands) -> (*Commands, Entity)` of `Std.Ecs`: an entity with a component or a tuple of them, through the stage of the system (`docs/app.md`, 6)
    - [ ] `despawn`, adding and removing components, and an error for a resource given to `spawn`
    - [ ] Flecs terms for `?T`, `!T` and `$T`
    - [ ] Boxing of recursive types
    - [ ] Clones, drops and loops
    - [ ] Bundled `tcc` (Tiny C Compiler) for hot reload
  - [ ] GLSL
  - [ ] LLVM

- [ ] Command line
  - [x] `check`, `build` and `dump`
  - [x] Errors and warnings with source spans and hints
  - [x] `--message-format json`: one JSON object per command, its status and all its errors and warnings, for editors
  - [x] A feature that is not supported yet ends with a compile error, not a crash
  - [ ] `build` produces a program
  - [ ] `--report-costs`
  - [ ] `run`, `new` and `test`
  - [ ] Choosing a target and a pointer size

- [ ] Packaging
  - [x] `xast.toml`
  - [x] Dependencies by path
  - [x] Finding Std
  - [x] `scripts/install-linux.sh` and `scripts/install-windows.bat`: per-user install, like the other Xast tools
  - [ ] Use of the `[api]` table
  - [ ] `[dataflow]` table and per-package modes
  - [ ] Dependency versions, a lock file and remote dependencies
  - [ ] Linking the C output of dependencies
  - [ ] `[native]` table: headers, include directories, libraries and `pkg-config` packages, passed to the C compiler by `build`
  - [ ] `[app]` table: pipelines, the stop and the generated `main` (`docs/app.md`, 2)
    - [x] `run` as `"once"`, `"every-frame"` and `"at-exit"`, `stop.frames`
    - [x] `@Pipeline(Name)` on a system and `default-pipeline`; systems run in the order they are written, a module after the modules it imports
    - [x] `Std.ControlFlow.Quit` ends the loop, and `main` returns its code (`docs/app.md`, 2)
    - [ ] `{ fixed = N }`, `after`, `schedule`, `thread`, `workers`, `@After`

- [ ] Standard library
  - [x] `Prelude`, `Bool`, `Char`, `Num`, `Ops`, `Option`, `Result`, `String`, `Error`, `Function`, `Trace`
  - [ ] ECS resources
    - [x] `Console` in `Std.Console`, with the `printInt` intrinsic
    - [ ] `FileSystem`
    - [x] Registering them in the world for `with *R` resources, created by a system
  - [ ] `Std.Alloc` intrinsics
  - [ ] Effects: a token such as `*Frame`, taken and handed back by calls with side effects, orders them (`readInt (*Console) -> (Int, *Console)`)
  - [ ] `Vec`
  - [ ] `String` over bytes

- [ ] Native bindings
  - [ ] Rules for a binding, written in `docs/`:
    - a leaf resource (`Texture`, `Sound`) is an `extern type` with `@Drop(unloadTexture)`
    - a type that owns other resources (`Font`, `Material`) is an opaque `extern type` without fields, otherwise the compiler would free its parts a second time
    - a function that gives a resource to a container takes it with `*` and does not hand it back: `setMaterialTexture (*Material, Int, *Texture) -> *Material`, so a later use or `unloadTexture` of the same texture is a compile error, not a double free
    - the signature is trusted (`docs/uniqueness-questions.md`, P7): a wrong `*` brings the double free back
  - [ ] An ownership table of the library, written by hand from its C sources (`UnloadMaterial` unloads the textures of its maps, `UnloadModel` does not); `raylib_api.json` does not say who owns what
  - [ ] Declarations generated from `raylib_api.json`, with the table applied
  - [ ] Raylib, a small slice for a demo: window (a token with `@Drop(closeWindow)`), frame loop on Flecs systems, shapes, text, keyboard
  - [ ] The rest of the Raylib API
