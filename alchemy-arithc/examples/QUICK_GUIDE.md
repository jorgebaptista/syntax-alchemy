# 🎯 Quick Examples Guide

**TL;DR**: Run `./run_all.sh` in the examples directory to see all outputs!

---

## 🚀 Quick Tests

```bash
cd examples

# Single example
../arith run factorial.exp

# All examples at once
./run_all.sh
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

## 💡 Learning Tips

**For your defense**, pick 2-3 examples to trace through completely:

### Recommended Defense Examples:

1. **`factorial.exp`** - Shows recursion, functions, parameters
2. **`bubble_sort.exp`** - Shows loops, lists, list indexing, mutations
3. **`let_expressions.exp`** - Shows polymorphism, local scopes

### What to Practice:

For each example, be ready to explain:
- What tokens the lexer produces
- What AST nodes are created
- How variables are stored (global vs local)
- What assembly gets generated
- How the runtime system is used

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

## 🔥 Pro Tip

Want to see the generated assembly?

```bash
../arith compile factorial.exp
cat factorial.s | less  # View the assembly
```

This is GOLD for understanding how the compiler works! 💎

---

**Good luck with your defense! 🎓**
