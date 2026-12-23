# ⚗️ Syntax Alchemy

**Transmuting syntax into meaning.**  
A growing collection of experimental interpreters, compilers, and language design studies — where abstract syntax is melted, purified, and reshaped into executable form.

Each project within *Syntax Alchemy* explores a new transformation:

- From high-level languages to machine code
- From expressions to evaluation
- From grammar to semantics

Welcome to the lab — where logic meets imagination.

<img width="1024" height="1024" alt="banner" src="https://github.com/user-attachments/assets/abb95299-9080-4714-a50a-edaa71c898c5" />

---

## 🧪 The Alchemies

Each experiment lives in its own `alchemy-*` directory, complete with source code, tests, and documentation.

| Project | Status | Description |
|---------|--------|-------------|
| [alchemy-arithc](./alchemy-arithc) | ✨ Complete | Arith language compiler to x86-64 assembly, with Hindley-Milner type inference |

**→ See [docs/ROADMAP.md](./docs/ROADMAP.md) for the development plan.**

---

## 📖 Labs

Independent learning exercises from the compiler course:

| Lab | Topic | Status |
|-----|-------|--------|
| [td2-mini-python](./labs/td2-mini-python) | Mini-Python interpreter | ✅ Complete |
| [td3-algorithm-w](./labs/td3-algorithm-w) | Type inference | ✅ Complete |
| [td4-automata](./labs/td4-automata) | DFA from regex | Not started |
| [td5-ll1-parser](./labs/td5-ll1-parser) | LL(1) parsing | Not started |
| [td6-mini-turtle](./labs/td6-mini-turtle) | Turtle graphics | Not started |

**→ See [labs/README.md](./labs/README.md) for how labs connect to the main project.**

---

## 🚀 Quick Start

```bash
# Requires Linux or WSL with OCaml 5.4, dune, menhir and gcc
cd alchemy-arithc
dune build && dune test

# Compile and run an example
./arith run examples/factorial.exp
```

**→** See **[CONTRIBUTING.md](./CONTRIBUTING.md)** for detailed setup and workflow.

---

## 📚 Documentation

- **[AGENTS.md](./docs/AGENTS.md)** — Development guidelines, structure, and philosophy
- **[Project tracker](./docs/labs/README.md)** — Projects and status
- **[Examples](./alchemy-arithc/examples/README.md)** — Arith programs and their output
- **[CONTRIBUTING.md](./CONTRIBUTING.md)** — How to contribute

---

## 📜 License

MIT License - See [LICENSE](./LICENSE) for details.

The licence covers our own code and documentation. These belong to their authors and are included for reference:

- The course handouts in [docs/labs](./docs/labs) (TD1–TD6) and [lab-assignment.md](./alchemy-arithc/docs/lab-assignment.md), and any starter code supplied with them.
- The `X86_64` library ([x86_64.ml](./alchemy-arithc/src/x86_64.ml), [x86_64.mli](./alchemy-arithc/src/x86_64.mli)) by Jean-Christophe Filliâtre and Kim Nguyen, and its [reference](./alchemy-arithc/docs/x86-64-reference.md), translated and adapted by Simão Melo de Sousa.

---

*"From abstract syntax to executable form — the great work continues."*
