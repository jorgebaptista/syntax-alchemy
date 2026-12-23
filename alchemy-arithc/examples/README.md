# Arith Examples Collection

A comprehensive set of example programs demonstrating the features of the Arith language.

## Quick Start

Compile and run any example:
```bash
./arith run examples/<filename>.exp
```

Or manually:
```bash
./_build/default/src/arithc.bc examples/<filename>.exp
gcc -g -no-pie examples/<filename>.s -o examples/<filename>.out
./examples/<filename>.out
```

---

## 🔢 Algorithm Examples

### **factorial.exp** - Factorial calculation
Classic recursive factorial function.
```
Expected output: 120
```

### **fibonacci.exp** - Fibonacci sequence
Recursive Fibonacci implementation printing first 10 numbers.
```
Expected output: 0, 1, 1, 2, 3, 5, 8, 13, 21, 34
```

### **prime_checker.exp** - Prime number testing
Check if numbers are prime using trial division.
```
Expected output: True, True, False, True
```

### **gcd.exp** - Greatest Common Divisor
Euclidean algorithm for GCD.
```
Expected output: 6, 5, 1
```

### **power.exp** - Fast exponentiation
Efficient power calculation using divide-and-conquer.
```
Expected output: 1024, 81, 125
```

### **collatz.exp** - Collatz conjecture
Count steps to reach 1 in Collatz sequence.
```
Expected output: 6, 111, 25
```

### **digit_sum.exp** - Sum of digits
Calculate sum of all digits in a number.
```
Expected output: 6, 30, 1
```

### **tower_of_hanoi.exp** - Tower of Hanoi moves
Calculate minimum moves for Tower of Hanoi.
```
Expected output: 1, 3, 7, 15, 31
```

### **ackermann.exp** - Ackermann function
Famous recursive function (warning: grows very fast!).
```
Expected output: 1, 4, 7, 29
```

---

## 📋 List Operations

### **list_sum.exp** - Sum list elements
Sum all numbers in a list.
```
Expected output: 15, 100
```

### **list_max.exp** - Find maximum
Find largest element in a list.
```
Expected output: 9, 200
```

### **bubble_sort.exp** - Bubble sort
Sort a list using bubble sort algorithm.
```
Expected output: [64, 34, 25, 12, 22, 11, 90], [11, 12, 22, 25, 34, 64, 90]
```

### **list_reverse.exp** - Reverse list
Reverse a list in-place.
```
Expected output: [1, 2, 3, 4, 5], [5, 4, 3, 2, 1]
```

### **list_filter.exp** - Filter even numbers
Extract even numbers from a list.
```
Expected output: [1, 2, ..., 10], [2, 4, 6, 8, 10]
```

### **nested_lists.exp** - Matrix operations
Working with nested lists (2D arrays).
```
Expected output: Various matrix elements and diagonal sum (15)
```

---

## 🔤 String Examples

### **string_concat.exp** - String concatenation
Building strings with concatenation.
```
Expected output: "Hello", "World", "Hello World", "The quick brown fox"
```

### **string_comparison.exp** - String comparisons
Comparing strings lexicographically.
```
Expected output: True, True, True, True, "Hello World", True
```

---

## 🎯 Language Feature Demos

### **arithmetic_demo.exp** - Arithmetic operations
All arithmetic operators and precedence.
```
Expected output: 13, 7, 30, 3, 1, 14, 20, 5, 10, -5, 5
```

### **comparison_demo.exp** - Comparison & boolean ops
All comparison and logical operators.
```
Expected output: Various True/False values
```

### **range_demo.exp** - Using list(range(n))
Generate number sequences with range.
```
Expected output: [0,1,2,3,4], [0,1,...,9], 45, squares 0,1,4,9,16
```

### **let_expressions.exp** - Local variables with let
Polymorphic let and nested scopes.
```
Expected output: 25, 25, 20, 2, 1
```

### **polymorphism_demo.exp** - Let-polymorphism
One `let` binding used at several types ([explanation](../docs/features/polymorphism.md)).
```
Expected output: 5, 1, 1, 5, 2, 999
```

### **function_type_demo.exp** - Function type inference
A function whose parameter types are inferred.
```
Expected output: 5, 30
```

### **simple_add.exp** - Smallest program
A single `print`.
```
Expected output: 3
```

### **countdown.exp** - FizzBuzz-style pattern
Conditional logic demonstration.
```
Expected output: 1, 2, 1, 4, 2, 1, 7, ...
```

---

## 🎮 Quick Test

Test a few examples to make sure everything works:

```bash
# Classic algorithms
./arith run examples/factorial.exp
./arith run examples/fibonacci.exp
./arith run examples/gcd.exp

# List operations
./arith run examples/bubble_sort.exp
./arith run examples/list_sum.exp

# String operations
./arith run examples/string_concat.exp

# Language features
./arith run examples/let_expressions.exp
```

---

## 📚 Learning Path

**Beginner** (understand basics):
1. arithmetic_demo.exp
2. comparison_demo.exp
3. factorial.exp
4. list_sum.exp
5. string_concat.exp

**Intermediate** (control flow):
1. prime_checker.exp
2. gcd.exp
3. collatz.exp
4. list_filter.exp
5. bubble_sort.exp

**Advanced** (recursion & complex logic):
1. fibonacci.exp
2. power.exp
3. tower_of_hanoi.exp
4. ackermann.exp
5. let_expressions.exp

---

## 💡 Tips

- All examples include comments explaining what they do
- Start simple and work your way up to complex algorithms
- Try modifying the examples to experiment
- Use these for understanding compilation output (check the .s files!)
- See [QUICK_GUIDE.md](QUICK_GUIDE.md) for a one-page table and a traced example
