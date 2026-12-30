# Run-time semantics of Xast

How a program is evaluated and how it fails. The ownership rules are in [uniqueness.md](uniqueness.md), the types in [type-inference.md](type-inference.md), and the order of instructions that implements this document in [lowering.md](lowering.md).

Marks: **[decided]** is agreed, **[open]** needs a decision. Nothing here depends on the target language: every backend keeps these rules.

## 1. Evaluation [decided]

- **Evaluation is strict.** An argument or a `let` binding is evaluated before it is used. There is no lazy evaluation: it rarely pays off, and it would hide when values are created and freed, which the ownership model needs to know.
- **The order is fixed.** Arguments are evaluated from left to right, then the call happens. `let` bindings are evaluated in order, before the body. A `match` evaluates its scrutinee first and then tries the arms from top to bottom.
- **Only the chosen branch is evaluated.** This holds for `if` and for `match`.
- **`&&` and `||` short-circuit.** `a && b` means `if a then b else False`, and `a || b` means `if a then True else b`, so `x /= 0 && 10 / x > 1` is safe. They are declared as functions in `Std.Ops`, but the compiler gives them this meaning, since the arguments of a function are all evaluated first.

The order is a rule of the language and not an accident of the target. Lowering writes it out as a list of instructions (`lowering.md`); `&&` and `||` are lowered as a `match` on the left operand, and the right operand is evaluated inside one of its branches only.

## 2. Failure [decided]

- **`error` is bottom.** `error (Message) -> a` has every type, because it never returns. Evaluating it ends the program: it prints the message and the source location, and the exit code is not zero. It cannot be caught, and nothing is unwound. For now `error (String) -> a` takes only a string literal [implemented]; section 2.1 is the plan.
- **Nothing is freed on the way out.** `@Drop` functions do not run when the program ends in `error`; the process ends and the system takes the memory back.
- **Other failures are `error` too.** `unwrap` of `None` calls it already. Whether the library functions that can fail (indexing a `Vec`, division) abort or return an `Option` or `Result` is decided per function, in its signature.

A branch that ends in `error` produces no value, and no value has to be consumed there: a value that is alive is simply forgotten, like on any other branch (`uniqueness.md`, 2.5).

### 2.1 Messages [decided]

A message is text with values in it, and printing it allocates nothing.

```haskell
fn checkHealth (hp : Int, maxHp : Int) =
   if hp < 0 then error "hp went below zero: {hp}, max {maxHp}" else hp
```

- **Interpolation.** `{expr}` in a string literal puts the value there; `{{` and `}}` are the braces themselves. A literal given where a `Message` is expected is a `Message`, with or without `{}`.
- **Pieces.** The compiler splits the literal into pieces, known at compile time: the text `"hp went below zero: "`, the value `hp`, the text `", max "`, the value `maxHp`. No string is built. The consumer, such as `error`, writes the pieces one by one straight to where they go, so the message never exists whole in memory.
- **What can be put in.** The type of a value in `{}` must be of the closed kind `displayable`: the number types, `Bool`, `Char`, later `String`. As with `number` and `concatenative` (`uniqueness-std.md`, P18), user types are never added; their fields are put in instead: `"{pos.x}, {pos.y}"`.
- **The value of a message** is a pointer to an array of pieces and their count. Each piece is a tag of the kind (text, `Int`, `Float`, ...) and its data. The text points to the literal, which is in the static memory of the program. A number is copied into its piece. The array is a local of the function that writes the literal, in its frame on the stack, with a size known at compile time, so making a message costs no allocation.
- **A message only goes down.** It may be passed to a read parameter: `fn fail (message : Message) -> a = error message` gets the message while the frame of its caller, which holds the pieces, is still alive. It cannot be returned, stored in a value or kept in a component, since the pieces would be gone with that frame. This is the rule of a lambda that borrows (`uniqueness.md`, 2.7).
- **Strings come later.** A `String` piece refers to the string instead of copying it, which the rule above already allows. A `String` made from a message is an explicit `format (Message) -> String`, which allocates where it is called.
- **The same messages print.** `print (*Console, Message) -> *Console` and `debugTrace` take a `Message`; `printInt` becomes `print console "{x}"`.

Rust does the same with `format_args!`: `fmt::Arguments` holds the pieces of text and references to the values on the stack, and its lifetime keeps it from being returned. Rust gives each value a formatting function through `Display`; Xast has no traits, so a piece has a tag of the closed kind instead.

The steps:
1. `error "literal"`: the message and the place of the call, then the program ends. [implemented]
2. Interpolation, given straight to `error` or `print`: every piece is seen at the call, so it is written out piece by piece, with no array. [later]
3. `Message` as a value, for a message passed on to another function. [later]
4. `@TrackCaller` on a function, so that its `error` points at the call of the function, as for `unwrap`. [later]

## 3. Arithmetic [decided]

Literals are checked against their type at compile time ([implemented]). Run-time overflow follows the same default as Rust:

- **Overflow** of `+`, `-`, `*` and unary `-` on integers: a debug build aborts with "arithmetic overflow" (as `error`); a release build **wraps** around, two's complement, and never has undefined behavior. The check is off in release builds for speed.
- **Explicit forms** in `Std.Num` say what is meant and behave the same in every build: `wrappingAdd`, `saturatingAdd`, `checkedAdd` (returns an `Option`), and the same for subtraction and multiplication.
- **Division and remainder by zero** abort in every build, and so do `MIN / -1` and `MIN % -1`: the cost of the check is small, and the result would otherwise be undefined.
- **Shifts** by the width of the type or more follow the same rule as overflow: a debug build aborts, a release build reduces the shift amount modulo the width.
- **Floating point** follows IEEE 754 and never aborts: `1.0 / 0.0` is infinity, and `0.0 / 0.0` is NaN.

The way to choose between debug and release is a build profile (`xastc build --release`, debug by default). The profile is set only by this flag and is the same for the whole build; there is no per-package setting in `xast.toml`.
