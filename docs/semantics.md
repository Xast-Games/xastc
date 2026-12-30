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
fn writePos (Pos, *Writer) -> *Writer;
fn writePos p out = out |> write $"({p.x}, {p.y})"

fn checkHealth (hp : Int, maxHp : Int, pos : Pos) =
   if hp < 0 then error $"hp went below zero: {hp}, max {maxHp}, at {writePos pos}" else hp
```

- **`$"..."` interpolates.** `{expr}` in it puts the value there; `{{` and `}}` are the braces themselves. `$"..."` is always a `Message`, never a `String`, so no string is built behind the scenes. A plain `"..."` never interpolates: its braces are just braces, and it is a `String` or a `Message`, whichever is expected, as `3` is an `Int` or a `Long`. A plain string with `{name}` in it gets no warning; running the program shows the braces.
- **Pieces.** The parser splits `$"..."` into pieces, known at compile time: the text `"hp went below zero: "`, the value `hp`, and so on. The consumer, such as `error`, writes the pieces one by one straight to where they go, so the message never exists whole in memory.
- **The writer.** `Writer` is where the pieces go: the error output for `error`, the standard output for `print`, a growing `String` for `format`. A piece is written into it, and nothing else can be done with it.
- **What a piece can be.** Text; a value of the closed kind `displayable` (the number types, `Bool`, `Char`, later `String`); or a function `fn(*Writer) -> *Writer`, which writes itself. A function is never `displayable`, so the type of `{expr}` says which it is.
- **`{x}` is short for a writer function.** `{hp}` means `{writeInt hp}`. As with `number` and `concatenative` (`uniqueness-std.md`, P18), user types are never added to `displayable`. A user type is written by its own function instead, given its value by partial application: `{writePos pos}`. The writer is the last parameter, so that partial application leaves it, and so that `out |> writePos p |> write ", "` works.
- **Generic code takes the writer function as an argument**, as a dictionary in Haskell, written by hand:

```haskell
fn fail (a, fn(a, *Writer) -> *Writer) -> b;
fn fail value writeValue = error $"bad value: {writeValue value}"
```

- **The value of a message** is a pointer to an array of pieces and their count. Text points to the literal, which is in the static memory of the program. A number is copied into its piece. A writer function is a pointer to its code and a pointer to its environment, here to `pos`. The array is a local of the function that writes the literal, in its frame on the stack, with a size known at compile time, so making a message costs no allocation.
- **A message only goes down.** It may be passed to a read parameter: `fail` above gets the message while the frame of its caller, which holds the pieces, is still alive. It cannot be returned, stored in a value or kept in a component, since the pieces would be gone with that frame.
- **So a writer function in a message is a lambda that borrows** (`uniqueness.md`, 2.7): it is never kept, so its environment is on the stack and its captures are reads. This is one rule, not two: a message is pieces of text and borrowing lambdas. Two things follow from it:
  - a writer function takes its value by reading it; `writePos (*Pos, *Writer)` would move `pos` into a lambda that borrows, which is an error;
  - a function cannot return a writer, as in `fn showPos (p : Pos) = write $"({p.x}, {p.y})"`: the lambda would be kept. A writer function takes the writer itself, as `writePos` does.
- **Strings come later.** A `String` piece refers to the string instead of copying it, which the rule above already allows. A `String` made from a message is an explicit `format (Message) -> String`, which allocates where it is called.
- **The same messages print.** `print (Message, *Console) -> *Console` and `debugTrace` take a `Message`; `printInt` becomes `print $"{x}"`.

Rust does the same with `format_args!`. `fmt::Arguments` holds the pieces of text and, for each value, a pointer to it and the function that formats it; its lifetime keeps it from being returned. The formatting functions write into a `Formatter`, which is the writer: nothing is allocated unless the writer is a `String`. Rust picks the function of each value through `Display`. Xast has no traits, so the function is given by partial application, and `displayable` only saves writing it for the built-in types.

The steps:
1. `error "literal"`: the message and the place of the call, then the program ends. [implemented]
2. `$"..."` given straight to `error` or `print`. Every piece is seen at the call, so each is written out there, and a writer function is called directly: no array and no lambda. [later]
3. `Message` as a value, for a message passed on to another function: the array of pieces, and writer functions as lambdas that borrow (`uniqueness-implementation.md`, step 13, its first half). [later]
4. `@TrackCaller` on a function, so that its `error` points at the call of the function, as for `unwrap`. [later]

## 3. Arithmetic [decided]

Literals are checked against their type at compile time ([implemented]). Run-time overflow follows the same default as Rust:

- **Overflow** of `+`, `-`, `*` and unary `-` on integers: a debug build aborts with "arithmetic overflow" (as `error`); a release build **wraps** around, two's complement, and never has undefined behavior. The check is off in release builds for speed.
- **Explicit forms** in `Std.Num` say what is meant and behave the same in every build: `wrappingAdd`, `saturatingAdd`, `checkedAdd` (returns an `Option`), and the same for subtraction and multiplication.
- **Division and remainder by zero** abort in every build, and so do `MIN / -1` and `MIN % -1`: the cost of the check is small, and the result would otherwise be undefined.
- **Shifts** by the width of the type or more follow the same rule as overflow: a debug build aborts, a release build reduces the shift amount modulo the width.
- **Floating point** follows IEEE 754 and never aborts: `1.0 / 0.0` is infinity, and `0.0 / 0.0` is NaN.

The way to choose between debug and release is a build profile (`xastc build --release`, debug by default). The profile is set only by this flag and is the same for the whole build; there is no per-package setting in `xast.toml`.
