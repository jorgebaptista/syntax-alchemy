# 🚀 Arithc Cheat Sheet

**Print this out for your defense!**

---

## Pipeline (memorize this!)

```
.exp  →  Lexer  →  Parser  →  AST  →  Typecheck  →  Compile  →  .s  →  GCC  →  binary
         (tokens)  (grammar)         (validate)    (codegen)
```

---

## Files at a Glance

| File | What it does |
|------|--------------|
| `arithc.ml` | Main entry point, orchestrates pipeline |
| `lexer.mll` | ocamllex: characters → tokens |
| `parser.mly` | Menhir: tokens → AST |
| `ast.ml` | Type definitions for AST |
| `typecheck.ml` | Type inference + validation |
| `compile.ml` | AST → x86-64 assembly |
| `x86_64.ml` | OCaml DSL for assembly |

---

## Bit Tagging (64-bit values)

| Type | Tag (3 LSBs) | Example |
|------|--------------|---------|
| `int` | `001` (1) | `5` → `(5<<3)\|1` = `41` |
| `bool false` | `010` (2) | `2` |
| `bool true` | `1010` (10) | `10` |
| `none` | `011` (3) | `3` |
| `string` | `100` (4) | `ptr \| 4` |
| `list` | `000` (0) | aligned pointer |

**Tag/Untag:**
```asm
# Tag int:   shlq $3, %rax ; orq $1, %rax
# Untag int: sarq $3, %rax
# Untag ptr: andq $-8, %rax
```

---

## Variable Storage

| Kind | Where | Access |
|------|-------|--------|
| Global | `.data` | `movq x, %rax` |
| Local | Stack | `movq -8(%rbp), %rax` |
| Param | Stack (above rbp) | `movq 16(%rbp), %rax` |

---

## Stack Frame

```
                    ┌─────────────┐
                    │   param 2   │  +24(%rbp)
                    ├─────────────┤
                    │   param 1   │  +16(%rbp)
                    ├─────────────┤
                    │  ret addr   │  +8(%rbp)
       call f ───→  ├─────────────┤
                    │  saved rbp  │  ← %rbp
                    ├─────────────┤
                    │  local 1    │  -8(%rbp)
                    ├─────────────┤
                    │  local 2    │  -16(%rbp)
                    └─────────────┘  ← %rsp
```

---

## Expression Compilation (Stack-based)

```
2 + 3:
  push 2        → Stack: [2]
  push 3        → Stack: [2, 3]
  pop rdi       → rdi = 3
  pop rax       → rax = 2
  add rdi, rax  → rax = 5
  push rax      → Stack: [5]
```

---

## Control Flow Pattern

**If:**
```asm
    # eval condition
    jz .Lelse
    # then branch
    jmp .Lend
.Lelse:
    # else branch
.Lend:
```

**While:**
```asm
.Lstart:
    # eval condition
    jz .Lend
    # body
    jmp .Lstart
.Lend:
```

---

## List Memory Layout

```
┌───────────┬──────────┬──────────┬──────────┐
│ len (8B)  │ elem[0]  │ elem[1]  │   ...    │
└───────────┴──────────┴──────────┴──────────┘
↑ pointer (tag = 0)
```

---

## Type Inference Key Points

1. **Fresh variables**: `TVar` for unknowns
2. **Unification**: Make types equal, propagate constraints
3. **Polymorphic let**: `let x = [] in ...` → `x` can be different types
4. **Monomorphic set/functions**: One type only

---

## Runtime Functions

| Function | Purpose |
|----------|---------|
| `is_true` | Value → 0/1 (truthiness) |
| `compare_value` | Compare two values → -1/0/1 |
| `print_value` | Print any value |
| `runtime_error` | Print error, exit(1) |

---

## Truthiness

| Type | True when |
|------|-----------|
| int | `!= 0` |
| bool | `== True` |
| string | `!= ""` |
| list | `len > 0` |
| None | Never |

---

## Key OCaml Patterns

```ocaml
(* Concatenate assembly *)
code1 ++ code2 ++ code3

(* Pattern match on AST *)
match expr with
| Cst i -> ...
| Binop (Add, e1, e2) -> ...

(* Build environment *)
StrMap.add name offset env
```

---

## Quick Answers

**Q: Why bit tagging?**
A: Store type info with values, distinguish at runtime.

**Q: Why 16-byte alignment?**
A: System V ABI requires it for C function calls.

**Q: How does recursion work?**
A: Each call gets its own stack frame with saved rbp/return address.

**Q: What's polymorphic let?**
A: Generalize type variables so same binding can have multiple types.

---

**You've got this! 💪**
