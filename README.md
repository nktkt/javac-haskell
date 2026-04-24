# javac-haskell

A Java-subset compiler written in **Haskell**, from scratch, with three independent execution backends:

1. **Tree-walking interpreter** — evaluates the AST directly.
2. **Stack-VM bytecode** — compiles the AST to a custom stack-based IR and runs it on a built-in VM.
3. **JVM `.class` emitter** — emits standard Java 8 class files (major version 52, with a valid `StackMapTable`) that run on any JVM via `java -cp . ClassName`.

All three backends produce byte-identical output to the reference `javac`/`java` toolchain on every example program.

---

## Quick start

```bash
# GHC + cabal required (tested on GHC 9.14.1 / cabal 3.16).
# Build:
cabal build

# Run an example via the tree-walking interpreter (default):
cabal run javac -- examples/Fact.java
# => 3628800

# Run it through the stack-VM backend:
cabal run javac -- -vm examples/Fact.java

# Emit a real JVM .class file and run it with the standard `java`:
cabal run javac -- -jvm examples/Fact.java
java -cp . Fact
# => 3628800
```

---

## Supported Java subset

- A single top-level `class` containing `static` methods.
- Primitive types: `int`, `boolean`, `String`.
- `void` return type.
- Local variable declarations with lexical scopes; no redeclaration in the same scope.
- Arithmetic: `+ - * / %` (with `+` overloaded for string concatenation, including `int + String` / `String + int` in either order).
- Comparisons: `== != < > <= >=` (generic equality for `int`, `boolean`, `String`).
- Logical operators: `&& || !` (with short-circuit evaluation).
- Unary `-`, `!`.
- Control flow: `if` / `else`, `while`, `for` (desugared to `while`).
- `return` with or without a value.
- Static method calls across methods of the same class; forward references are allowed.
- `System.out.println(...)` for `int`, `boolean`, and `String`.
- `public static void main(String[] args)` entry point.

Not supported: arrays, objects, `new`, multiple classes, inheritance, casts, fields, `this`, exceptions.

---

## Project layout

```
javac-haskell/
├── app/Main.hs           Driver. Parses CLI flags; runs the chosen backend.
├── src/
│   ├── Token.hs          Tokens produced by the lexer.
│   ├── Ast.hs            AST types.
│   ├── Lexer.hs          Hand-written pure lexer (whitespace, comments,
│   │                      strings, keywords, 2-char operators).
│   ├── Parser.hs         Recursive-descent parser built on a hand-rolled
│   │                      state monad (no `mtl`, no parser-combinator libs).
│   ├── Typecheck.hs      Scoped type checker; catches type mismatches,
│   │                      unknown vars/methods, arity errors, missing returns.
│   ├── Interp.hs         Tree-walking interpreter using `IORef` frames.
│   ├── Bytecode.hs       Stack-VM instruction set + pretty printer.
│   ├── Compile.hs        AST → stack-VM bytecode (two-pass: emit abstract
│   │                      instructions with named labels, then resolve to
│   │                      absolute PCs).
│   ├── VM.hs             Stack-VM executor in `IO`, with per-frame locals
│   │                      and an operand stack.
│   ├── JvmClass.hs       Constant-pool builder + class-file byte serializer
│   │                      (per JVM Spec §4), including StackMapTable.
│   └── JvmCompile.hs     AST → JVM bytecode (StringBuilder-based concat,
│                          materialize-bool pattern for comparisons,
│                          full-frame StackMapTable emission).
├── test/Spec.hs          In-process tests covering interp + bytecode + VM.
└── examples/             Hello, Fact, FizzBuzz, Fib, Gcd, Prime — all run
                          on every backend and match `javac`/`java` exactly.
```

---

## Pipeline

```
              Java source
                   │
                   ▼
              Lexer (Lexer.hs)   →  [Located Token]
                   │
                   ▼
              Parser (Parser.hs) →  Program
                   │
                   ▼
              Typechecker (Typecheck.hs)
                   │
           ┌───────┼───────────────────────┐
           ▼       ▼                       ▼
       Interp   Compile.hs →           JvmCompile.hs →
                Bytecode.hs             JvmClass.hs
                  │                           │
                  ▼                           ▼
                VM.hs                   .class file → `java`
```

- **Interp**: direct AST walk in `IO`; short-circuit via Haskell's `&&`/`||`; `return` implemented as a custom exception caught at the method boundary.
- **Bytecode VM**: custom stack IR with 20 opcodes (`PUSH_INT/BOOL/STR`, `LOAD/STORE`, `ADD_I/…/MOD_I`, `CONCAT`, `EQ_V/NEQ_V`, `LT_I/…`, `NOT_B`, `JMP/JMP_IF_FALSE/JMP_IF_TRUE`, `CALL/RET/RET_VOID`, `PRINTLN_I/B/S`, `POP`, `NEG_I`). Locals and operand stack live in `IORef`s; `CALL` creates a new frame, `RET` pops.
- **JVM backend**: hand-written class file writer. Builds a de-duplicated constant pool. Emits bytecode that leaves operands on the JVM operand stack and uses `java.lang.StringBuilder` for string concatenation. Tracks a symbolic frame during emission to compute `max_stack`, `max_locals`, and a `StackMapTable` with `full_frame` entries at every branch target. Handles dead code after unconditional jumps by restoring the frame at the next label. Targets major version 52 (Java 8) and passes `java -Xverify:all` cleanly on every example.

---

## Testing

```bash
cabal test
```

The in-process suite covers:

- Positive cases: factorial, arithmetic precedence, while loops with accumulator, string concatenation with int coercion, short-circuit evaluation.
- Negative cases: bad initializer types, comparisons of mismatched types, wrong return type, wrong arity, missing return, duplicate declaration, unknown variable / method, non-bool `if` condition.
- Compile-then-run: smoke tests that the bytecode path executes factorial and small programs end-to-end.

A sibling repository contains the same compiler implemented in OCaml, plus a cross-implementation differential test that verifies every example produces byte-identical output across **seven** paths: real `javac`/`java`, OCaml interpreter, OCaml VM, OCaml JVM, Haskell interpreter, Haskell VM, and Haskell JVM.

---

## Dependencies

- GHC ≥ 9.6 (tested on 9.14.1).
- cabal ≥ 3.0.
- `base` only — no `containers`, no `bytestring`, no `mtl`, no parser-combinator libraries. The lexer, parser, state threading, constant pool, and class file serializer are all hand-written.

---

## License

MIT.
