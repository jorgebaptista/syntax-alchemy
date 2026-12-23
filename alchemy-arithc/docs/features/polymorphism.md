# Polymorphic Type Checking in Arithc

## Overview

The Arithc compiler implements **let-polymorphism** (Hindley-Milner type system) using **Algorithm W**. This means:
- **Let bindings** can be used at multiple types (polymorphic)
- **Function parameters** are monomorphic (bound to one type)
- Type inference is automatic with unification

---

## Key Example: polymorphism_demo.exp

```arith
# 1. Regular variable - monomorphic
set x = 5
print x         # x is bound to int forever

# 2. Let expression - POLYMORPHIC!
print (let id = [] in len(id + [1]))         # id :: [int]
print (let id = [] in len(id + ["hello"]))   # id :: [string]
# Same binding 'id', but used at TWO DIFFERENT TYPES!

# 3. Empty list used at multiple types
print (let empty = [] in 
        (let nums = empty + [1, 2, 3] in      # empty :: [int]
          (let strs = empty + ["a", "b"] in   # empty :: [string]
            len(nums) + len(strs))))

# 4. Let polymorphism vs function parameters
print (let f = [] in len(f + [1]) + len(f + [True]))  # OK: f is polymorphic

# This would FAIL:
# def bad(xs) (
#   return len(xs + [1]) + len(xs + [True])  # Error: xs is monomorphic!
# )
```

**Output:**
```
5
1
1
5
2
999
```

---

## How It Works: Algorithm W

### 1. Type Schemes (Polymorphic Types)

In [typecheck.ml](../../src/typecheck.ml):

```ocaml
(* A schema represents a potentially polymorphic type *)
type schema = { 
  vars : Vset.t;    (* Generalized type variables *)
  typ : typ          (* The actual type *)
}
```

- `vars` = set of type variables that can be instantiated differently each time
- `typ` = the type containing those variables

Example: `empty = []` has schema `∀α. [α]` (a list of any type α)

### 2. Generalization (Making Types Polymorphic)

When a **let binding** is created, we **generalize** its type:

```ocaml
(* From typecheck.ml *)
let generalize ~allow_globals env locals typ =
  let vars = Vset.diff (fvars typ) (env_fvars ~allow_globals env locals) in
  { vars; typ }
```

**Generalization finds all type variables in `typ` that are NOT constrained by the environment** and marks them as "generalizable" (polymorphic).

**Example:**
```arith
let id = []
```
- Type inferred: `[α]` where α is a fresh type variable
- Environment has no constraints on α
- **Generalized schema**: `∀α. [α]` (α can be anything)

### 3. Instantiation (Using Polymorphic Types)

When a polymorphic binding is **used**, we **instantiate** it with **fresh type variables**:

```ocaml
(* From typecheck.ml *)
let instantiate schema =
  let subs = ref Vmap.empty in
  let rec inst t =
    (* ... *)
    | TVar v ->
        if Vset.mem v schema.vars then
          (* Replace with fresh variable *)
          match Vmap.find_opt v !subs with
          | Some v' -> TVar v'
          | None ->
              let v' = V.create () in
              subs := Vmap.add v v' !subs;
              TVar v'
        else TVar v
  in
  inst schema.typ
```

**Example:**
```arith
let id = [] in len(id + [1]) + len(id + ["hello"])
```

1. `id` has schema `∀α. [α]`
2. First use: `id + [1]`
   - Instantiate: α₁ = fresh type variable
   - Unify: `[α₁]` = `[int]` → α₁ = int
3. Second use: `id + ["hello"]`
   - Instantiate: α₂ = **NEW** fresh variable (not α₁!)
   - Unify: `[α₂]` = `[string]` → α₂ = string
4. **Success!** Same binding used at two different types

### 4. Unification (Solving Type Constraints)

Unification makes two types equal by assigning type variables:

```ocaml
(* From typecheck.ml *)
let rec unify t1 t2 =
  match (head t1, head t2) with
  | TVar v1, TVar v2 when V.equal v1 v2 -> ()
  | TVar v, t | t, TVar v ->
      if occur v t then type_error (TVar v) t else v.def <- Some t  (* Assign! *)
  | TInt, TInt | TBool, TBool | TString, TString | TNone, TNone -> ()
  | TList t1', TList t2' -> unify t1' t2'
  | TFun (args1, ret1), TFun (args2, ret2) ->
      List.iter2 unify args1 args2;
      unify ret1 ret2
  | t1', t2' -> type_error t1' t2'  (* Type mismatch! *)
```

**Example:**
```arith
let x = [] in x + [1]
```
1. `x` has type `[α]` (fresh variable α)
2. `x + [1]` requires: `x :: [β]` and `[1] :: [int]` and `β = int`
3. Unify `[α]` with `[int]` → α = int
4. Result: `x :: [int]`

---

## Why Let-Polymorphism?

### ✅ Let bindings ARE polymorphic:

```arith
let id = [] in len(id + [1]) + len(id + [True])  # OK!
```

Each use of `id` gets a **fresh instantiation** of its schema.

### ❌ Function parameters are NOT:

```arith
def bad(xs) (
  return len(xs + [1]) + len(xs + [True])  # ERROR!
)
```

`xs` is a **function parameter** → monomorphic → bound to ONE type.
- First use: `xs + [1]` → xs :: [int]
- Second use: `xs + [True]` → xs :: [bool]
- **Conflict!** Cannot unify [int] with [bool]

This is called **let-polymorphism** or **ML-style polymorphism**.

---

## Examples in the Test Suite

### Example 1: let_expressions.exp

```arith
print (let xs = [] in len(xs + [1]) + len(xs + ["hello"]))
```

**Type checking:**
1. `xs` inferred as `[α]`
2. **Generalized** to `∀α. [α]`
3. First use: `xs + [1]`
   - Instantiate: `[β₁]` where β₁ is fresh
   - Unify: `[β₁]` = `[int]` → β₁ = int ✓
4. Second use: `xs + ["hello"]`
   - Instantiate: `[β₂]` where β₂ is **NEW** fresh
   - Unify: `[β₂]` = `[string]` → β₂ = string ✓
5. **Result:** 2 (both lists have length 1)

### Example 2: Nested Let Expressions

```arith
print (let empty = [] in 
        (let nums = empty + [1, 2, 3] in
          (let strs = empty + ["a", "b"] in
            len(nums) + len(strs))))
```

**Type checking:**
1. `empty` has schema `∀α. [α]`
2. `nums = empty + [1, 2, 3]`
   - Instantiate empty as `[β₁]`
   - Unify with `[int]` → β₁ = int
   - `nums :: [int]`
3. `strs = empty + ["a", "b"]`
   - Instantiate empty as `[β₂]` (**fresh!**)
   - Unify with `[string]` → β₂ = string
   - `strs :: [string]`
4. **Result:** 5 (3 + 2)

---

## Implementation Details

### Type Variables (TVar)

```ocaml
type tvar = {
  id : int;                    (* Unique identifier *)
  mutable def : typ option;    (* Definition (if solved) *)
}
```

- Start as `None` (unknown)
- Unification sets `def` to `Some type`
- `head` function follows chains of definitions

### Path Compression

```ocaml
let rec head = function
  | TVar v -> (
      match v.def with
      | None -> TVar v
      | Some t ->
          let h = head t in
          v.def <- Some h;  (* Compress path! *)
          h)
  | t -> t
```

Optimization: After resolving α → β → int, update α.def directly to int.

### Free Variables (fvars)

```ocaml
let rec fvars t =
  match head t with
  | TInt | TBool | TString | TNone -> Vset.empty
  | TList t' -> fvars t'
  | TFun (args, ret) -> (* union of all fvars *)
  | TVar v -> Vset.singleton v
```

Finds all type variables in a type that are **not yet solved**.

---

## Try It

```bash
./arith run examples/polymorphism_demo.exp
```

**Why can't function parameters be polymorphic?** Algorithm W only generalizes `let` bindings. Polymorphic parameters need a richer type system (System F), where full type inference is undecidable.

---

## Summary

| Construct | Polymorphic? | Example |
|-----------|-------------|---------|
| Let binding | ✅ Yes | `let x = [] in len(x + [1]) + len(x + ["a"])` |
| Function param | ❌ No | `def f(x) return x` — x has one type |
| Global variable | ❌ No | `set x = []` — x bound to one type |

**The magic**: Each time you **use** a polymorphic let binding, you get a **fresh instantiation** of its type scheme with **new type variables** that can unify independently!
