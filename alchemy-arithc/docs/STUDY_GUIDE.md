# 🎓 Arithc Compiler Study Guide

**Quick Defense Prep: From Zero to Hero in One Night**

This guide will help you understand the Arith compiler from the ground up. Work through it section by section.

---

## 📋 Table of Contents

1. [The Big Picture](#1-the-big-picture-5-min)
2. [Compiler Pipeline](#2-compiler-pipeline-15-min)
3. [The Language (Arith)](#3-the-language-arith-20-min)
4. [Lexer Deep Dive](#4-lexer-deep-dive-20-min)
5. [Parser Deep Dive](#5-parser-deep-dive-30-min)
6. [Type Checking](#6-type-checking-30-min)
7. [Code Generation](#7-code-generation-45-min)
8. [Runtime System](#8-runtime-system-20-min)
9. [Feature-by-Feature Breakdown](#9-feature-by-feature-breakdown-30-min)
10. [Common Defense Questions](#10-common-defense-questions)

---

## 1. The Big Picture (5 min)

### What is Arithc?

Arithc is a **compiler** that transforms programs written in the **Arith language** into **x86-64 assembly**, which can then be assembled and linked to produce native executables.

```
┌─────────────┐      ┌─────────────┐      ┌─────────────┐      ┌────────────┐
│  .exp file  │ ──→  │   arithc    │ ──→  │  .s file    │ ──→  │  binary    │
│ (Arith src) │      │ (compiler)  │      │ (assembly)  │      │(executable)│
└─────────────┘      └─────────────┘      └─────────────┘      └────────────┘
                            ↑                    ↓
                      Written in OCaml      Assembled by GCC
```

### Key Files at a Glance

| File | Role | One-liner |
|------|------|-----------|
| `arithc.ml` | Entry point | Orchestrates the pipeline |
| `lexer.mll` | Lexical analysis | Text → Tokens |
| `parser.mly` | Syntactic analysis | Tokens → AST |
| `ast.ml` | Data structures | Defines the AST types |
| `typecheck.ml` | Type checking | Validates types, infers when needed |
| `compile.ml` | Code generation | AST → x86-64 assembly |
| `x86_64.ml` | Assembly helpers | OCaml DSL for generating asm |

---

## 2. Compiler Pipeline (15 min)

The compiler follows the classic **frontend → backend** structure:

```
                 FRONTEND                              BACKEND
    ┌────────────────────────────────────┐    ┌─────────────────────┐
    │                                    │    │                     │
    ▼                                    │    ▼                     │
 Source    →   Lexer   →   Parser   →   AST  →  Typecheck  →  Compile  →  .s file
 (.exp)       (tokens)    (grammar)           (validate)    (codegen)
    │            │           │                     │             │
    │            │           │                     │             │
 "set x=10"   SET IDENT     Set("x",           Types OK      movq $80,%rax
              EQ CST(10)    Cst(10))                          movq %rax,x
```

### Pipeline in Code (`arithc.ml`)

```ocaml
(* 1. Read source file into lexing buffer *)
let buf = Lexing.from_channel f in

(* 2. Parse: Lexer + Parser work together *)
let p = Parser.prog Lexer.token buf in

(* 3. Type check *)
ignore (Typecheck.check_program p);

(* 4. Compile to assembly *)
Compile.compile_program p !ofile
```

### 🎯 Key Insight
The **AST** (Abstract Syntax Tree) is the central data structure. Every phase after parsing works with the AST.

---

## 3. The Language (Arith) (20 min)

### Program Structure

An Arith program consists of:
1. **Function definitions** (at the top)
2. **Top-level statements** (the "main" code)

```
def factorial(n) (        ← Function definition
  if n <= 1 then 
    return 1 
  else 
    return n * factorial(n - 1)
)

set x = 5                 ← Top-level statements
print factorial(x)
```

### AST Types (`ast.ml`)

```ocaml
(* A program = function definitions + statements *)
type program = def list * stmt list

(* A function definition *)
and def = string * string list * stmt list
       (* name     params       body *)

(* Statements (actions) *)
and stmt =
  | Set of string * expr        (* set x = e *)
  | SetIndex of expr * expr * expr (* set a[i] = e *)
  | Print of expr               (* print e *)
  | Expr of expr                (* evaluate, discard result *)
  | If of expr * stmt list * stmt list
  | While of expr * stmt list
  | For of string * expr * stmt list
  | Return of expr

(* Expressions (values) *)
and expr =
  | Cst of int                  (* 42 *)
  | Bool of bool                (* true, false *)
  | Str of string               (* "hello" *)
  | NoneLit                     (* None *)
  | Var of string               (* x *)
  | Binop of binop * expr * expr
  | Unop of unop * expr
  | Call of string * expr list  (* f(a, b) *)
  | Letin of string * expr * expr (* let x = e1 in e2 *)
  | IfExpr of expr * expr * expr
  | ListLit of expr list        (* [1, 2, 3] *)
  | ListRange of expr           (* list(range(n)) *)
  | Get of expr * expr          (* a[i] *)
  | Len of expr                 (* len(a) *)
```

### Language Features Summary

| Feature | Syntax | Example |
|---------|--------|---------|
| **Integers** | `123` | `print 42` |
| **Booleans** | `true`/`false` | `print true` |
| **Strings** | `"..."` | `print "hello"` |
| **None** | `None` | `print None` |
| **Variables** | `set x = e` | `set x = 10` |
| **Local vars** | `let x = e1 in e2` | `let x = 3 in x * x` |
| **Arithmetic** | `+ - * / %` | `print 2 + 3 * 4` |
| **Comparisons** | `== != < <= > >=` | `print 1 < 2` |
| **Logic** | `and or not` | `print true and false` |
| **Conditionals** | `if...then...else` | `if x > 0 then print x else print 0` |
| **While** | `while...do...done` | `while i < 10 do ... done` |
| **For** | `for...in...do...done` | `for x in [1,2,3] do print x done` |
| **Functions** | `def f(x) (...)` | `def add(a,b) (return a+b)` |
| **Lists** | `[e1, e2, ...]` | `set a = [1, 2, 3]` |
| **Indexing** | `e[i]` | `print a[0]` |
| **Length** | `len(e)` | `print len(a)` |
| **Range** | `list(range(n))` | `set r = list(range(5))` |

---

## 4. Lexer Deep Dive (20 min)

The **lexer** (lexical analyzer) transforms a stream of characters into a stream of **tokens**.

### File: `lexer.mll`

This is an **ocamllex** file — it defines patterns and actions.

### Structure

```ocaml
{
  (* Header: OCaml code run before lexing *)
  open Parser   (* Import token types from parser *)
  
  (* Keyword table *)
  let kwd_tbl = [
    "let", LET;
    "in", IN;
    "set", SET;
    "print", PRINT;
    "if", IF;
    (* ... more keywords *)
  ]
  
  let id_or_kwd s = try List.assoc s kwd_tbl with _ -> IDENT s
}

(* Character class definitions *)
let letter = ['a'-'z' 'A'-'Z']
let digit = ['0'-'9']
let ident = letter (letter | digit | '_')*
let integer = ['0'-'9']+
let space = [' ' '\t']

(* Main lexer rule *)
rule token = parse
  | '\n'        { new_line lexbuf; token lexbuf }  (* Track line numbers *)
  | "#" [^'\n']* '\n' { new_line lexbuf; token lexbuf }  (* Comments *)
  | space+      { token lexbuf }                   (* Skip whitespace *)
  | ident as id { id_or_kwd id }                   (* Identifiers/keywords *)
  | '+'         { PLUS }
  | '-'         { MINUS }
  | '*'         { TIMES }
  | '/'         { DIV }
  | "=="        { EQEQ }
  | integer as s { CST (int_of_string s) }
  | '"'         { STRING (string lexbuf) }         (* Start string *)
  | eof         { EOF }
  | _ as c      { raise (Lexing_error c) }

(* String lexer (separate rule) *)
and string = parse
  | '"'         { Buffer.contents string_buffer }
  | "\\n"       { Buffer.add_char string_buffer '\n'; string lexbuf }
  | _ as c      { Buffer.add_char string_buffer c; string lexbuf }
```

### Token Types (defined in `parser.mly`)

```ocaml
%token <int> CST          (* Integer constants *)
%token <string> IDENT     (* Identifiers *)
%token <string> STRING    (* String literals *)
%token SET, LET, IN, PRINT
%token TRUE, FALSE, NONE
%token IF, THEN, ELSE
%token WHILE, DO, DONE
%token DEF, RETURN
(* ... etc *)
```

### 🎯 Key Insight
The lexer handles:
- **Tokenization**: Breaking input into meaningful units
- **Whitespace/comment removal**: Ignored by the parser
- **String escape sequences**: `\n`, `\"`, `\\`
- **Line tracking**: For error messages

---

## 5. Parser Deep Dive (30 min)

The **parser** transforms a stream of tokens into an **AST**.

### File: `parser.mly`

This is a **Menhir** file — it defines a grammar using BNF-like notation.

### Grammar Structure

```ocaml
%{
  open Ast   (* Import AST types *)
%}

(* Token declarations *)
%token <int> CST
%token SET, LET, IN, PRINT
(* ... *)

(* Precedence and associativity (low to high) *)
%nonassoc IN
%right ELSE              (* Dangling else resolution *)
%left OR
%left AND
%left EQEQ NEQ
%left LT LE GT GE
%left PLUS MINUS
%left TIMES DIV MOD
%nonassoc NOT
%nonassoc uminus         (* Unary minus *)
%nonassoc LSQ            (* Array indexing *)

(* Entry point *)
%start prog
%type <Ast.program> prog

%%

(* Grammar rules *)
prog:
| dl = list(def) s = opt_stmts EOF { (dl, s) }
;

def:
| DEF f = IDENT LP params = separated_list(COMMA, IDENT) RP b = block
    { (f, params, b) }
;

stmt:
| SET id = IDENT EQ e = expr { Set (id, e) }
| PRINT e = expr             { Print e }
| IF e = expr THEN b1 = block ELSE b2 = block { If (e, b1, b2) }
| WHILE e = expr DO b = while_block DONE { While (e, b) }
(* ... etc *)
;

expr:
| c = CST                            { Cst c }
| TRUE                               { Bool true }
| id = IDENT                         { Var id }
| e1 = expr PLUS e2 = expr           { Binop (Add, e1, e2) }
| LP e = expr RP                     { e }  (* Grouping *)
(* ... etc *)
;
```

### Precedence Example

Given: `2 + 3 * 4`

Without precedence: ambiguous — could be `(2+3)*4` or `2+(3*4)`

With `%left TIMES` having higher precedence than `%left PLUS`:
- Parser builds: `Binop(Add, Cst 2, Binop(Mul, Cst 3, Cst 4))`
- Which means: `2 + (3 * 4) = 14` ✓

### 🎯 Key Insight
The parser:
- Uses **operator precedence** to resolve ambiguity
- Builds **AST nodes** using semantic actions `{ ... }`
- Returns a complete `program` type (functions + statements)

---

## 6. Type Checking (30 min)

The **type checker** validates that the program is type-safe before code generation.

### File: `typecheck.ml`

### Type System

```ocaml
type typ =
  | TInt                    (* int *)
  | TBool                   (* bool *)
  | TString                 (* string *)
  | TNone                   (* None *)
  | TList of typ            (* list[T] *)
  | TFun of typ list * typ  (* (T1, T2) -> R *)
  | TVar of tvar            (* Type variable (for inference) *)

(* Type variable for inference *)
and tvar = {
  id : int;
  mutable def : typ option;  (* Set when unified *)
}
```

### Type Inference with Unification

The compiler uses **Algorithm W** style inference:

1. **Create fresh type variables** for unknowns
2. **Unify types** when they must match
3. **Propagate constraints** through the program

```ocaml
(* Unification: make two types equal *)
let rec unify t1 t2 =
  match (head t1, head t2) with
  | TInt, TInt -> ()           (* Same type: OK *)
  | TBool, TBool -> ()
  | TList t1', TList t2' -> unify t1' t2'  (* Recurse *)
  | TVar v, t | t, TVar v ->   (* Variable: bind it *)
      if occur v t then type_error (TVar v) t
      else v.def <- Some t
  | t1', t2' -> type_error t1' t2'  (* Mismatch: error *)
```

### Polymorphic `let`

```arith
let xs = [] in len(xs + [1]) + len(xs + ["a"])
```

This works because:
1. `xs` gets type `list['a]` (polymorphic)
2. First use: `xs` instantiated as `list[int]`
3. Second use: `xs` instantiated as `list[string]`

### Type Checking Flow

```ocaml
let check_program (defs, stmts) =
  (* 1. Register all function signatures *)
  let env = List.fold_left register_function empty_env defs in
  
  (* 2. Check each function body *)
  List.iter (check_def env) defs;
  
  (* 3. Check top-level statements *)
  let _, globals = check_block env env.globals ... stmts in
  { env with globals }
```

### 🎯 Key Insight
The type checker:
- **Infers** types when not explicitly given
- **Unifies** types to ensure consistency
- **Generalizes** `let` bindings for polymorphism
- **Rejects** programs with type errors before code generation

---

## 7. Code Generation (45 min)

The **code generator** transforms the AST into x86-64 assembly.

### File: `compile.ml`

### Value Representation (Bit Tagging)

All values are represented as 64-bit words with **tag bits** in the 3 LSBs:

```
┌──────────────────────────────────────────────────────────┬─────┐
│                    Payload (61 bits)                     │ Tag │
│                                                          │(3b) │
└──────────────────────────────────────────────────────────┴─────┘
```

| Type | Tag | Representation |
|------|-----|----------------|
| `int` | 1 (`001`) | `(value << 3) \| 1` |
| `bool false` | 2 (`010`) | `2` |
| `bool true` | 10 (`1010`) | `10` (tag 2 + bit 3 set) |
| `none` | 3 (`011`) | `3` |
| `string` | 4 (`100`) | `pointer \| 4` |
| `list` | 0 (`000`) | aligned pointer (tag = 0) |

### Tagging/Untagging in Code

```ocaml
(* Tag an integer in rax *)
let tag_int_rax = shlq (imm 3) !%rax ++ orq (imm tag_int) !%rax

(* Untag an integer in rax *)
let untag_int_rax = sarq (imm 3) !%rax

(* Untag a pointer (clear low 3 bits) *)
let untag_ptr_rax = andq (imm (-8)) !%rax
```

### Stack-Based Evaluation

Expressions are evaluated by pushing results onto the stack:

```
Expression: 2 + 3 * 4

1. push_int 2         Stack: [2]
2. push_int 3         Stack: [2, 3]
3. push_int 4         Stack: [2, 3, 4]
4. pop rdi, pop rax   Stack: [2]     rax=3, rdi=4
5. imulq rdi, rax                     rax=12
6. push rax           Stack: [2, 12]
7. pop rdi, pop rax   Stack: []      rax=2, rdi=12
8. addq rdi, rax                      rax=14
9. push rax           Stack: [14]    ← Result!
```

### Compiling Expressions

```ocaml
let rec compile_expr ... = function
  | Cst i -> push_int i
  
  | Binop (Add, e1, e2) ->
      compile_expr e1                (* Stack: [..., v1] *)
      ++ compile_expr e2             (* Stack: [..., v1, v2] *)
      ++ popq rdi                    (* rdi = v2 *)
      ++ popq rax                    (* rax = v1 *)
      ++ untag_int_rax               (* Remove tag *)
      ++ untag_int_rdi
      ++ addq !%rdi !%rax            (* rax = v1 + v2 *)
      ++ tag_int_rax                 (* Re-tag *)
      ++ pushq !%rax                 (* Stack: [..., result] *)
  
  | Var x ->
      if StrMap.mem x env then       (* Local variable *)
        pushq (ind ~ofs:offset rbp)
      else                           (* Global variable *)
        pushq (lab x)
```

### Variable Storage

| Kind | Storage | Access |
|------|---------|--------|
| **Global** | `.data` segment | `movq x, %rax` (label) |
| **Local** | Stack frame | `movq -8(%rbp), %rax` (offset from rbp) |
| **Parameter** | Stack (above rbp) | `movq 16(%rbp), %rax` |

### Function Call Convention

```
Before call:            After prologue:         Stack grows ↓
                        
                        ┌─────────────┐
                        │   param 2   │  +24(%rbp)
                        ├─────────────┤
                        │   param 1   │  +16(%rbp)
                        ├─────────────┤
                        │  ret addr   │  +8(%rbp)
    call f ──────────→  ├─────────────┤
                        │  saved rbp  │  ← %rbp
                        ├─────────────┤
                        │  local 1    │  -8(%rbp)
                        ├─────────────┤
                        │  local 2    │  -16(%rbp)
                        └─────────────┘  ← %rsp
```

### Compiling Functions

```ocaml
let compile_function (name, params, body) =
  (* Create return label *)
  let ret_label = new_label (".Lret_" ^ name) in
  
  (* Build parameter environment: offset from rbp *)
  let env = ... in  (* param1 → +16, param2 → +24, etc *)
  
  (* Compile body *)
  let body_code, _, _ = compile_block_fn ... body in
  
  (* Generate assembly *)
  label (func_label name)           (* fun_<name>: *)
  ++ pushq !%rbp                    (* Save old frame pointer *)
  ++ movq !%rsp !%rbp               (* Set new frame pointer *)
  ++ subq (imm frame_size) !%rsp    (* Allocate locals *)
  ++ body_code                      (* Function body *)
  ++ movq (imm tag_none) !%rax      (* Default return: None *)
  ++ label ret_label                (* Return point *)
  ++ movq !%rbp !%rsp               (* Restore stack pointer *)
  ++ popq rbp                       (* Restore frame pointer *)
  ++ ret                            (* Return to caller *)
```

### Control Flow Compilation

**If-Then-Else:**
```ocaml
| If (cond, then_stmts, else_stmts) ->
    let lbl_else = new_label ".Lelse" in
    let lbl_end = new_label ".Lendif" in
    
    compile_expr cond               (* Evaluate condition *)
    ++ popq rdi                     (* Get result *)
    ++ call "is_true"               (* Convert to 0/1 *)
    ++ testq !%rax !%rax
    ++ jz lbl_else                  (* If false, jump to else *)
    ++ compile_block then_stmts     (* Then branch *)
    ++ jmp lbl_end                  (* Skip else *)
    ++ label lbl_else
    ++ compile_block else_stmts     (* Else branch *)
    ++ label lbl_end
```

**While Loop:**
```ocaml
| While (cond, body) ->
    let lbl_start = new_label ".Lwhile" in
    let lbl_end = new_label ".Lendwhile" in
    
    label lbl_start                 (* Loop start *)
    ++ compile_expr cond            (* Evaluate condition *)
    ++ popq rdi
    ++ call "is_true"
    ++ testq !%rax !%rax
    ++ jz lbl_end                   (* If false, exit loop *)
    ++ compile_block body           (* Loop body *)
    ++ jmp lbl_start                (* Jump back to start *)
    ++ label lbl_end                (* Loop exit *)
```

### 🎯 Key Insight
The code generator:
- Uses **bit tagging** for uniform value representation
- Uses **stack-based evaluation** for expressions
- Uses **labels and jumps** for control flow
- Maintains **16-byte stack alignment** for libc calls

---

## 8. Runtime System (20 min)

The compiler includes a small **runtime** in the generated assembly.

### Runtime Functions (in `compile.ml`)

| Function | Purpose |
|----------|---------|
| `print_int` | Print an integer using `printf` |
| `print_string` | Print a string using `printf` |
| `print_newline` | Print `\n` using `putchar` |
| `print_value` | Print any value (dispatches by tag) |
| `is_true` | Convert value to truthiness (0 or 1) |
| `compare_value` | Compare two values (returns -1, 0, 1) |
| `runtime_error` | Print error message and exit |
| `string_concat` | Concatenate two strings |
| `list_concat` | Concatenate two lists |

### Truthiness (`is_true`)

| Type | True when... |
|------|--------------|
| `int` | `!= 0` |
| `bool` | `== True` |
| `string` | Not empty (`""` is false) |
| `list` | Not empty (`[]` is false) |
| `None` | Always false |

### Error Handling

```ocaml
let runtime_error_call depth msg_label =
  leaq (lab msg_label) rdi     (* Load error message *)
  ++ call_aligned depth "runtime_error"
```

Errors detected at runtime:
- Division by zero
- Index out of range
- Type mismatch in operations
- `len` on non-list
- `range` with non-integer or negative

### Data Section

The `.data` section contains:
- Format strings for `printf`
- Error message strings
- String literals from the program
- Global variables (initialized to `None`)

---

## 9. Feature-by-Feature Breakdown (30 min)

### Feature: Arithmetic

**Arith code:** `print 2 + 3`

**AST:** `Print(Binop(Add, Cst 2, Cst 3))`

**Generated assembly:**
```asm
    # push_int 2
    movq $17, %rax         # 2 << 3 | 1 = 17
    pushq %rax
    
    # push_int 3
    movq $25, %rax         # 3 << 3 | 1 = 25
    pushq %rax
    
    # Add
    popq %rdi
    popq %rax
    sarq $3, %rax          # Untag: 17 >> 3 = 2
    sarq $3, %rdi          # Untag: 25 >> 3 = 3
    addq %rdi, %rax        # 2 + 3 = 5
    shlq $3, %rax          # Tag: 5 << 3 = 40
    orq $1, %rax           # 40 | 1 = 41
    pushq %rax
    
    # print
    popq %rdi
    call print_value
    call print_newline
```

### Feature: Variables

**Global variable:**
```arith
set x = 10
print x
```

**Generated:**
```asm
# In .data section:
x:  .quad 3                # Initialized to None (tag 3)

# In .text section:
    # set x = 10
    movq $81, %rax         # 10 << 3 | 1 = 81
    pushq %rax
    popq %rax
    movq %rax, x           # Store in global
    
    # print x
    pushq x                # Load from global
    popq %rdi
    call print_value
```

**Local variable:**
```arith
print (let x = 3 in x * x)
```

**Generated:**
```asm
    # let x = 3
    movq $25, %rax         # 3 << 3 | 1
    pushq %rax
    popq %rax
    movq %rax, -8(%rbp)    # Store at offset -8
    
    # x * x
    pushq -8(%rbp)         # Load x
    pushq -8(%rbp)         # Load x again
    popq %rdi
    popq %rax
    sarq $3, %rax
    sarq $3, %rdi
    imulq %rdi, %rax
    shlq $3, %rax
    orq $1, %rax
    pushq %rax
```

### Feature: Functions

**Arith code:**
```arith
def add(x, y) (
  return x + y
)
print add(2, 3)
```

**Generated:**
```asm
fun_add:
    pushq %rbp
    movq %rsp, %rbp
    
    # x is at 24(%rbp), y is at 16(%rbp)
    pushq 24(%rbp)         # Push x
    pushq 16(%rbp)         # Push y
    popq %rdi
    popq %rax
    # ... add and tag ...
    popq %rax              # Result in rax
    jmp .Lret_add0
    
.Lret_add0:
    movq %rbp, %rsp
    popq %rbp
    ret

# Call site:
    pushq $17              # Push 2
    pushq $25              # Push 3
    call fun_add
    addq $16, %rsp         # Clean up args
    pushq %rax             # Push result
```

### Feature: Lists

**Memory layout:**
```
┌──────────────┬──────────────┬──────────────┬──────────────┐
│  len (int64) │   elem[0]    │   elem[1]    │     ...      │
│     = 3      │  (tagged)    │  (tagged)    │              │
└──────────────┴──────────────┴──────────────┴──────────────┘
 ↑
 pointer (tag = 0, aligned)
```

**Operations:**
- `len(list)`: Read first 8 bytes, tag as int
- `list[i]`: Check bounds, return `elem[i+1]`
- `list(range(n))`: Allocate and fill with 0..n-1

### Feature: Conditionals

**Short-circuit AND:**
```arith
print true and false
```

```asm
    # Evaluate true
    pushq $10              # tag_bool_true = 10
    
    # Check if true
    movq (%rsp), %rdi
    call is_true
    testq %rax, %rax
    jz .Land_false0        # If false, skip second operand
    
    # Pop first, evaluate second
    addq $8, %rsp
    pushq $2               # tag_bool_false = 2
    jmp .Land_end0
    
.Land_false0:
    # First was false, keep it on stack
    
.Land_end0:
```

---

## 10. Common Defense Questions

### Q: What is the compilation pipeline?

**A:** Source code → Lexer (tokens) → Parser (AST) → Type checker (validated AST) → Code generator (assembly) → GCC (binary)

### Q: Why use bit tagging?

**A:** To store type information alongside values efficiently. We can represent all types in 64-bit words and distinguish them at runtime using the low 3 bits.

### Q: How are variables stored?

**A:**
- **Globals**: `.data` section, accessed by label
- **Locals**: Stack frame, accessed by offset from `%rbp`
- **Parameters**: Stack (above `%rbp`), pushed by caller

### Q: How do you handle recursion?

**A:** Each function call gets its own stack frame. The return address and caller's `%rbp` are saved, so recursive calls don't clobber each other's state.

### Q: What's the difference between statements and expressions?

**A:**
- **Expressions** produce values (pushed to stack)
- **Statements** perform actions (don't leave values on stack)

### Q: How does type inference work?

**A:** We use Algorithm W:
1. Assign fresh type variables to unknowns
2. Collect constraints from the program
3. Unify types to solve constraints
4. Report errors if unification fails

### Q: Why 16-byte stack alignment?

**A:** The System V AMD64 ABI requires 16-byte alignment before `call`. If we don't align, functions like `printf` may crash or produce wrong results.

### Q: How are lists represented?

**A:** As heap-allocated arrays: first 8 bytes = length, then elements. The pointer has tag 0 (aligned), so we can distinguish lists from other values.

### Q: What happens on error (e.g., division by zero)?

**A:** We check at runtime before the operation. If invalid, we jump to `runtime_error`, which prints a message and calls `exit(1)`.

### Q: What's polymorphic `let`?

**A:** In `let x = [] in ...`, the type of `x` is generalized to `∀α. list[α]`. Each use can instantiate it differently, so `x` can be both `list[int]` and `list[string]` in the same scope.

---

## 🚀 Quick Review Checklist

Before your defense, make sure you can:

- [ ] Draw the compilation pipeline
- [ ] Explain what each file does
- [ ] Describe bit tagging and why it's used
- [ ] Show how a simple expression compiles to assembly
- [ ] Explain the difference between global and local variables
- [ ] Describe how function calls work (stack frames)
- [ ] Explain type inference at a high level
- [ ] Identify where runtime checks happen

---

## 🎯 Study Strategy for Tonight

1. **Hour 1:** Read sections 1-3 (Big Picture, Pipeline, Language)
2. **Hour 2:** Read sections 4-5 (Lexer, Parser) — trace through a simple example
3. **Hour 3:** Read section 7 (Code Generation) — this is the most important!
4. **Hour 4:** Read sections 6, 8, 9 (Types, Runtime, Features)
5. **Before bed:** Review section 10 (Common Questions)
6. **Morning:** Quick review of section 10 + walk through one complete example

---

**Good luck with your defense! You've got this! 🎓**
