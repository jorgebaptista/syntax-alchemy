# 🎯 Quick Examples Guide

A one-page table of the examples. [README.md](README.md) lists their full output.

---

## 🚀 Quick Tests

```bash
# From alchemy-arithc/, after `dune build`
./arith run examples/factorial.exp

# Most examples at once
./examples/run_all.sh
```

---

## 📚 Examples by Category

### 🔢 Classic Algorithms
| File | Algorithm | Output Example |
|------|-----------|----------------|
| `factorial.exp` | Factorial (recursive) | `120` (5!) |
| `fibonacci.exp` | Fibonacci sequence | `0 1 1 2 3 5 8 13 21 34` |
| `gcd.exp` | Euclidean GCD | `6 5 1` |
| `power.exp` | Fast exponentiation | `1024 81 125` |
| `prime_checker.exp` | Primality test | `True True False True` |
| `tower_of_hanoi.exp` | Tower of Hanoi moves | `1 3 7 15 31` |
| `ackermann.exp` | Ackermann function | `1 4 7 29` |

### 📋 List Operations
| File | Operation | What it does |
|------|-----------|--------------|
| `list_sum.exp` | Sum list | Adds all elements |
| `list_max.exp` | Find maximum | Gets largest element |
| `bubble_sort.exp` | Bubble sort | Sorts list ascending |
| `list_filter.exp` | Filter evens | Extracts even numbers |
| `list_reverse.exp` | Reverse | Reverses list order |
| `nested_lists.exp` | 2D arrays | Matrix operations |

### 🔤 String Operations
| File | Feature | Example |
|------|---------|---------|
| `string_concat.exp` | Concatenation | `"Hello" + " " + "World"` |
| `string_comparison.exp` | Comparisons | `"apple" < "banana"` |

### 🎯 Language Features
| File | Feature | Demonstrates |
|------|---------|--------------|
| `let_expressions.exp` | Local vars | Polymorphic let binding |
| `polymorphism_demo.exp` | Polymorphism | One `let` binding used at several types |
| `function_type_demo.exp` | Inference | Inferred function types |
| `range_demo.exp` | Ranges | `list(range(n))` usage |
| `arithmetic_demo.exp` | Operators | `+ - * / %` and precedence |
| `comparison_demo.exp` | Booleans | `< > == != and or not` |
| `countdown.exp` | Conditionals | FizzBuzz-style logic |

### 🔬 Mathematical
| File | Concept | Description |
|------|---------|-------------|
| `collatz.exp` | Collatz conjecture | Steps to reach 1 |
| `digit_sum.exp` | Number manipulation | Sum digits of number |

---

## 🎓 Quick Trace: factorial.exp

**Source:**
```arith
def factorial(n) (
  if n <= 1 then return 1 else return n * factorial(n - 1)
)
print factorial(5)
```

**Tokens:** `DEF IDENT(factorial) LP IDENT(n) RP LP IF ...`

**AST:**
```
program = (
  [def("factorial", ["n"], [If(...)])],
  [Print(Call("factorial", [Cst 5]))]
)
```

**Variables:**
- `n` → parameter at `+16(%rbp)`
- Result → `%rax`

**Assembly highlights:**
- Function prologue: save `%rbp`, allocate frame
- Recursive call: push args, call `fun_factorial`
- Base case check: compare, conditional jump

**Output:** `120`

---

## Reading the generated assembly

```bash
./arith compile examples/factorial.exp
less examples/factorial.s
```
