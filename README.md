# PhySim — A Domain-Specific Language for 2D Physics Simulation

> **Write physics. See it move.**
> PhySim is a purpose-built DSL that lets you describe rigid bodies, forces, and collision behaviour in a clean, readable syntax — then compiles it down to a live, animated Python/Pygame simulation.

---

## Table of Contents

- [Overview](#overview)
- [Motivation](#motivation)
- [Target Users](#target-users)
- [Architecture](#architecture)
- [Language Reference](#language-reference)
  - [Program Structure](#program-structure)
  - [Bodies](#bodies)
  - [Forces](#forces)
  - [The Run Block](#the-run-block)
  - [Expressions](#expressions)
  - [Statements](#statements)
- [Type System](#type-system)
- [Static Analysis](#static-analysis)
- [Code Generation](#code-generation)
- [Getting Started](#getting-started)
- [Example Programs](#example-programs)
- [Project Structure](#project-structure)
- [User Evaluation & Impact](#user-evaluation-&-impact)
- [Team Contributions](#team-contributions)
- [Project Demo](#project-demo)
- [Design Notes](#design-notes)
  
---

## Overview

PhySim gives you a declarative way to specify a physics world. Instead of writing boilerplate Pygame loops and collision math by hand, you describe *what* exists and *what forces act* — PhySim handles the rest.

**What you get out of the box:**

- Rigid body simulation with Euler integration
- Circle–circle, rectangle–rectangle, and circle–rectangle elastic collision response
- Declarative force functions (gravity, drag, custom field forces, etc.)
- A static type checker and semantic analyser that catches errors *before* the simulation runs
- Direct transpilation to clean, runnable Python + Pygame code
- A real-time animated visualisation window

---

## Motivation

Traditional tools for building physics simulations—such as general-purpose programming languages or game engines—often require:

- Extensive setup (worlds, bodies, loops, etc.)
- Manual updates of physical properties (position, velocity, forces)
- Boilerplate-heavy code that obscures core physics logic

This DSL addresses these challenges by:

- Reducing setup and boilerplate — simulations can be written in just a few lines  
- Abstracting physics updates — no need to manually update motion step-by-step  
- Providing domain-level constructs — write directly in terms of bodies, forces, and motion  

The goal is to make simulations closer to how physics is conceptually understood, rather than how it is implemented in code.

---

## Target Users

This DSL is designed for:

- **Students & Educators**  
  Quickly create and visualize physics simulations without heavy programming overhead  

- **Researchers & Prototypers**  
  Rapidly test ideas and experiment with physical systems  

- **Game / Engine Developers**  
  Define custom physics behaviors using a high-level, expressive syntax  

---

## Architecture

PhySim is implemented in **OCaml** and follows a classic compiler pipeline:

```
Source Text
    │
    ▼
┌─────────────┐
│  Tokenizer  │  tokenizer.ml — hand-written lexer
└──────┬──────┘
       │  token list
       ▼
┌─────────────┐
│   Parser    │  parser.ml — recursive-descent parser
└──────┬──────┘
       │  program (AST)
       ▼
┌──────────────┐
│   Checker    │  checker.ml — type inference + static analysis
└──────┬───────┘
       │  (errors, warnings)
       ▼
┌──────────────┐
│   Codegen    │  codegen.ml — emits Python/Pygame source
└──────┬───────┘
       │
       ▼
  generated/output.py  →  pygame window
```

| Module | File | Responsibility |
|---|---|---|
| AST | `ast.ml` | Canonical type definitions for every language construct |
| Tokenizer | `tokenizer.ml` | Lexes source text into a token stream |
| Parser | `parser.ml` | Recursive-descent parser producing a typed AST |
| Checker | `checker.ml` | Type inference, scope analysis, semantic validation |
| Codegen | `codegen.ml` | AST → Python/Pygame source emission |
| Printer | `printer.ml` | Pretty-prints the AST (useful for debugging) |

---

## Language Reference

### Program Structure

A PhySim program has four sections in order:

```
<window width> <window height>   # optional — defaults to 800 600

<global variable assignments>    # optional

body <name> { ... }              # one or more bodies
...

force { ... }                    # zero or more forces
...

run {
    steps = <n>
    dt    = <timestep>
}
<run block statements>           # optional
```

---

### Bodies

A `body` represents a physical object in the simulation.

```
body ball {
    mass        = 1.0
    pos         = (400.0, 300.0)
    vel         = (50.0, 0.0)
    shape       = circle(15.0)
    restitution = 0.9
    tags        = ("bouncy", "player")
    energy      = 100.0          # custom property
}
```

| Field | Required | Type | Description |
|---|---|---|---|
| `pos` | ✅ | vector | Initial position `(x, y)` in pixels |
| `shape` | ✅ | shape | `circle(r)` or `box(w, h)` |
| `mass` | ✅ (dynamic) | number | Mass in simulation units |
| `vel` | ✅ (dynamic) | vector | Initial velocity `(vx, vy)` |
| `restitution` | ❌ | number ∈ [0, 1] | Bounciness — 0 is inelastic, 1 is perfectly elastic. Defaults to `1.0` |
| `tags` | ❌ | list of strings | Arbitrary string labels for tag-based filtering |
| `<name> = <expr>` | ❌ | any | Custom user-defined properties, accessible at runtime |

**Body types** are inferred automatically:
- Provide `mass` + `vel` → **Dynamic** (simulated under forces)
- Omit both → **Static** (immovable, acts as a boundary)

> ⚠️ Providing `mass` without `vel` or vice versa is a parse error.

---

### Forces

Forces are functions applied to bodies every simulation step. They are expressed as **lambda expressions** that receive a body and the current time, and must return a 2D force vector `(fx, fy)`.

```
force {
    (b) { (0.0, -9.8 * b.mass) }   # gravity
    targets = (ball1, ball2)         # optional: apply only to these bodies
}

force {
    (b) { (0.0, -9.8 * b.mass) }
    target_tags = ("heavy")          # optional: apply to all bodies with this tag
}
```

Omitting `targets` and `target_tags` applies the force to **all dynamic bodies**.

Inside the lambda, `time` and `dt` are available as built-in numeric identifiers.

---

### The Run Block

The run block defines how long the simulation runs and at what resolution.

```
run {
    steps = 3000.0
    dt    = 0.016
}
```

| Field | Type | Description |
|---|---|---|
| `steps` | number > 0 | Total number of simulation steps |
| `dt` | number > 0 | Time delta per step (seconds). `1/60 ≈ 0.016` for 60 fps |

Statements written **after** the closing `}` of the run block execute once per simulation step (see [Statements](#statements)).

---

### Expressions

PhySim has a rich expression language with full operator precedence.

#### Literals

| Syntax | Type | Example |
|---|---|---|
| Floating-point number | `number` | `9.8`, `3.14e2` |
| Boolean | `bool` | `true`, `false` |
| String | `string` | `"hello"` |
| 2D vector | `vector` | `(1.0, 2.0)` |

#### Arithmetic

| Operator | Types | Result |
|---|---|---|
| `+`, `-` | num, num | num |
| `+`, `-` | vec, vec | vec |
| `*` | num, num | num |
| `*` | num, vec or vec, num | vec (scalar multiplication) |
| `/` | num, num | num |
| `/` | vec, num | vec |
| `^` | num, num | num (exponentiation) |
| `-` (unary) | num or vec | negation |

#### Comparison & Logic

```
a > b    a >= b    a < b    a <= b    a == b    a != b
a and b    a or b    not a
```

#### Conditional Expression

```
if <cond> then <expr> else <expr>
```

#### Body Field Access

| Accessor | Type | Notes |
|---|---|---|
| `b.pos` | vector | Position |
| `b.vel` | vector | Velocity |
| `b.mass` | number | Mass |
| `b.radius` | number | Circle only |
| `b.width`, `b.height` | number | Rectangle only |
| `b.force` | vector | Accumulated force (dynamic only) |
| `b.accel` | vector | Computed acceleration (dynamic only) |
| `b.<prop>` | any | Custom user-defined property |
| `b.x`, `b.y` | number | X or Y component of any vector field |

#### Tag Checking

```
b.hastag("heavy")    # returns bool
```

#### Vector Utilities

| Function | Input | Output | Description |
|---|---|---|---|
| `mag(v)` | vector | number | Euclidean magnitude |
| `polar_to_rec(r, θ)` | two numbers | vector | Polar → Cartesian |
| `rec_to_polar(x, y)` | two numbers | vector | Cartesian → Polar |

---

### Statements

These are valid inside the run block (after `run { ... }`):

#### Variable Assignment

```
x = 3.14 * ball.mass
```

#### Property Assignment

```
ball.energy = ball.energy - 10.0
```

> ⚠️ Physics fields (`pos`, `vel`, `mass`, `radius`, `width`, `height`, `force`, `accel`) are **read-only** and cannot be assigned.

#### Conditional

```
if ball.pos.y < 0.0 {
    print(ball.pos)
} else {
    print("in bounds")
}
```

#### Print

```
print(ball.pos, ball.vel)
print("time:", time)
```

#### ForEach

Iterates over every body in the simulation. An optional filter condition can be provided:

```
foreach (b) {
    print(b.pos)
}

foreach (b, b.hastag("player")) {
    print("player at:", b.pos)
}
```

#### Impulse

Applies an instantaneous velocity change to a dynamic body:

```
impulse(ball, (0.0, 500.0))
```

#### On Collision

Executes a block when two specific bodies are detected to have collided in the current step:

```
oncollision(ball, wall) {
    print("hit!")
}
```

---

## Type System

The checker infers types for all expressions. The type universe is:

| Type | Description |
|---|---|
| `number` | Scalar floating-point value |
| `vector` | A 2-element numeric tuple `(x, y)` |
| `body` | A reference to a declared physics body |
| `bool` | Boolean |
| `string` | String literal |
| `undefined` | Identifier not yet declared (used to defer errors) |
| `unknown` | Type could not be resolved (triggers a type error) |

Type inference is structural and propagates through all operators, conditionals, body field accesses, and lambda bodies.

---

## Static Analysis

Before generating any code, the checker runs a comprehensive set of validations and reports **errors** and **warnings** separately.

**Errors (simulation will not run):**

- Undefined variable or identifier used before declaration
- Type mismatch in assignments, conditions, force return types, impulse arguments, etc.
- Force lambda does not return a vector
- Force `targets` list references an undeclared body
- Duplicate body names
- Reserved keyword used as a body or variable name
- Window or run parameters are non-positive or non-numeric
- Body missing required fields (`pos`, `shape`)
- Shape dimension is non-positive
- `radius` accessed on a rectangle body (and vice versa)
- `force`/`accel` accessed on a static body
- Division by literal zero
- Assignment to a read-only physics field
- Restitution outside [0, 1]
- `mass`/`vel` defined without each other

**Warnings (simulation will still run):**

- No bodies declared (empty simulation)
- Assigning to a property that was never declared on the body

---

## Code Generation

The code generator traverses the AST and emits a single self-contained Python file to `generated/output.py`. The generated file:

- Imports `pygame`, `math`, and `sys` — no other dependencies
- Represents each body as a Python dictionary with keys for all fields
- Compiles vector arithmetic from the DSL directly to Python list comprehensions
- Generates named force functions and applies them per body per step
- Runs a Euler integration loop: reset forces → apply forces → compute acceleration → update velocity → update position
- Handles circle–circle, rectangle–rectangle, and circle–rectangle collision detection and response with positional correction
- Renders all bodies using pygame's draw primitives (blue for dynamic, grey for static)
- Displays elapsed simulation time as an HUD overlay
- Keeps the window open after simulation ends

---

## Getting Started

### Prerequisites

- OCaml (≥ 4.12) with `dune`
- Python 3 (`pygame` required; virtual environment recommended)

#### Installing OCaml and dune

**macOS**

Install via [Homebrew](https://brew.sh):

```bash
brew install opam
opam init
eval $(opam env)
opam install dune
```

**Linux (Ubuntu / Debian)**

```bash
sudo apt update
sudo apt install opam -y
opam init
eval $(opam env)
opam install dune
```

**Windows (WSL)** — see the Windows Setup Guide below. Install OCaml and dune inside WSL following the Linux steps above.

#### Installing pygame

**macOS / Linux**

```bash
pip install pygame
```

**Windows** — PhySim runs inside WSL. See the Windows Setup Guide below.

---

## Windows Setup Guide

### Step 1 — Install WSL (Ubuntu)

Open **PowerShell as Administrator** (right-click the Start menu → *Windows PowerShell (Admin)*) and run:

```powershell
wsl --install
```

This installs WSL 2 and Ubuntu automatically. When it finishes, **restart your computer**.

After restarting, Ubuntu will launch and ask you to create a Linux username and password. These don't need to match your Windows credentials.

> If you already have WSL installed, run `wsl --status` in PowerShell to confirm you're on WSL 2. If not, run `wsl --set-default-version 2`.

### Step 2 — Install dependencies inside WSL

Open the **Ubuntu** app from the Start menu. Inside the Ubuntu terminal, run:

```bash
sudo apt install python3 python3-pip python3-venv opam -y

# Recommended in WSL
python3 -m venv venv
source venv/bin/activate

pip install pygame

opam init
eval $(opam env)
opam install dune
```

Verify everything installed correctly:

```bash
python3 --version   # Python 3.x.x
ocaml --version     # The OCaml toplevel, version 4.x.x
dune --version      # x.x.x
```

> Note:
> Using a virtual environment is optional on macOS/Linux but strongly recommended on WSL to avoid installation issues with pygame.

---

### Build

Navigate into the project folder first:

```bash
cd my-dsl
```

All commands below must be run from inside this folder.

### Build

```bash
dune build
```

### Run

Create a .phys file and write a program

```bash
dune exec bin/main.exe  <file-location/file-name.phys>
```

### Run Tests

```bash
dune runtest
```

### Try Sample Inputs

Sample input files are available in the `examples/` folder. You can run the program against any of them:

```bash
# Run with a specific example file
dune exec bin/main.exe examples/<file-name.phys>
```

---

## Example Programs

### Gravity with a Static Floor

```
800.0 600.0

body ball {
    mass        = 1.0
    pos         = (400.0, 500.0)
    vel         = (0.0, 0.0)
    shape       = circle(15.0)
    restitution = 0.8
}

body floor {
    pos   = (400.0, 30.0)
    shape = box(800.0, 20.0)
}

force {
    (b) { (0.0, -9.8 * b.mass) }
    targets = (ball)
}

run {
    steps = 3000.0
    dt    = 0.016
}
```

## Demo

https://github.com/user-attachments/assets/a06a875c-2333-45cf-9f4f-cd97df1e6161

### Conditional Thrust (Rocket)

```
800.0 600.0

body rocket {
    mass        = 1.0
    pos         = (400.0, 100.0)
    vel         = (0.0, 0.0)
    shape       = circle(12.0)
    restitution = 1.0
}

force {
    (b) { if time < 2.0 then (0.0, 50.0) else (0.0, -9.8 * b.mass) }
    targets = (rocket)
}

run {
    steps = 5000.0
    dt    = 0.016
}
```

## Demo

https://github.com/user-attachments/assets/f1e83b1d-dd9c-42db-8ee3-d1bee237f5cb

### Solar System

```
1500.0 800.0

G = 200.0

body sun {
    mass = 10000.0
    pos = (600.0, 400.0)
    vel = (0.0, 0.0)
    shape = circle(35.0)
    restitution = 0.0
}

body mercury {
    mass = 5.0
    pos = (680.0, 400.0)
    vel = (0.0, 158.11)
    shape = circle(3.0)
}

body venus {
    mass = 80.0
    pos = (750.0, 400.0)
    vel = (0.0, 115.47)
    shape = circle(6.0)
}

body earth {
    mass = 100.0
    pos = (850.0, 400.0)
    vel = (0.0, 89.44)
    shape = circle(7.0)
}

body moon {
    mass = 1.2
    pos = (865.0, 400.0)
    vel = (0.0, 125.95) # Earth's velocity + Moon's relative orbital velocity
    shape = circle(2.0)
}

body mars {
    mass = 10.0
    pos = (950.0, 400.0)
    vel = (0.0, 75.59)
    shape = circle(4.5)
}

body jupiter {
    mass = 318.0
    pos = (1150.0, 400.0)
    vel = (0.0, 60.30)
    shape = circle(16.0)
}

body saturn {
    mass = 95.0
    pos = (1350.0, 400.0)
    vel = (0.0, 51.64)
    shape = circle(13.0)
}

force {
    (p) {
        (sun.pos - p.pos) * ((G * sun.mass * p.mass) / (mag(sun.pos - p.pos) ^ 3.0))
    }
    targets = (mercury, venus, earth, moon, mars, jupiter, saturn)
}

force {
    (p) {
        (earth.pos - p.pos) * ((G * earth.mass * p.mass) / (mag(earth.pos - p.pos) ^ 3.0))
    }
    targets = (moon)
}

force {
    (p) {
        (moon.pos - p.pos) * ((G * moon.mass * p.mass) / (mag(moon.pos - p.pos) ^ 3.0))
    }
    targets = (earth)
}

run {
    steps = 200000.0
    dt = 0.016
}

```


## Demo

https://github.com/user-attachments/assets/f516ee13-79cb-42b3-9854-d92a5dbcd9c5

## Project Structure

```
.
├── lib/
│   ├── ast.ml           # AST type definitions
│   ├── tokenizer.ml     # Lexer
│   ├── parser.ml        # Recursive-descent parser
│   ├── checker.ml       # Type inference and static analysis
│   ├── codegen.ml       # Python/Pygame code emitter
│   └── printer.ml       # AST pretty-printer
├── bin/
│   └── main.ml          # Entry point
├── test/
│   └── ...              # Test suite
├── generated/
│   └── output.py        # Emitted simulation code (gitignored)
├── examples/
│   └── ...              # Example .phys programs
└── dune-project
```

---
## User Evaluation & Empirical Results

To validate the core design hypotheses of **PhySim**, a formal user evaluation study was conducted with a cohort of 10 participants at **IIT Kharagpur**. The cohort consisted of a mix of Computer Science students and domain-adjacent hobbyists, ranging from complete beginners to intermediate developers.

### **Questions Asked**
1. What best describes your programming experience?
2. After seeing a PhySim program for the first time, how quickly did you understand what it was simulating?
3. How natural and readable did you find the PhySim syntax compared to writing the same simulation in a general-purpose language like Python or Java? Give rating.
4. Which features of PhySim did you find most valuable for expressing physics simulations?
5. When you made a mistake in a PhySim program, how useful was the error message in helping you fix it?
6. How long do you think it would take a student with basic programming knowledge to write their first working simulation in PhySim from scratch?
7. How much did PhySim reduce the complexity of expressing a physics simulation compared to doing it in a general-purpose language? Give rating.
8. Where do you think PhySim would be most valuable if developed further ?
9. What is the one feature or capability that you felt was most missing from PhySim that would have made your simulation significantly easier or more powerful to write?
10. Overall, how would you rate PhySim as a domain-specific language for physics simulation?

### **Key Performance Metrics**
* **Rapid Intuitiveness:** 70% of participants understood PhySim's syntax within 60 seconds with zero prior instruction.
* **Zero Failure Rate:** 100% of participants successfully comprehended the simulation logic, with no users failing to understand the program after a few minutes of reading.
* **Superior Readability:** The DSL achieved an average **Readability Score of 4.6/5.0**, rated more readable than Python and Java by all participants.
* **Complexity Reduction:** Users reported a **4.3/5.0 for Complexity Reduction**, noting a significant decrease in setup and boilerplate overhead compared to general-purpose tools.

### **Study Methodology**
The evaluation utilized a three-phase protocol to test raw intuitiveness, productivity, and learnability:
1. **Cold Reading:** Participants read a PhySim program with zero explanation to test raw language intuitiveness.
2. **Authoring Task:** Participants wrote an original simulation from scratch to test productivity and learnability.
3. **Structured Survey:** A 10-question questionnaire covering readability, error feedback, complexity, and use-case fit.

### **Design Response & v2.0 Roadmap**
The study confirmed that **8 of 10 users** identified Teaching & Education as PhySim's highest-value application. Based on qualitative feedback, the following roadmap has been established for version 2.0:

| Feature | Status | Justification |
| :--- | :--- | :--- |
| **Custom body properties** | ✅ Prioritised | High demand; useful for many simulations. |
| **Body Grouping & Iteration** | ✅ Prioritised | Enables complex scene composition and batch control. |
| **Improvement in Error Messages** | ✅ Prioritised | Important for user to quickly debug the program. |
| **Rotation/Spinning Bodies** | ❌ Out of Scope | Requires things beyond the current DSL scope. |
| **Live Runtime Input** | ❌ Out of Scope | Contradicts the declarative, compile-time language model. |

**Overall User Rating: 4.4 / 5.0**

## Team Contributions

### [Palaksh Goyal](https://github.com/Palaksh100) — Roll No: 24CS10116
Served as team lead while contributing extensively to core system design and implementation. Developed key components including the AST structure, AST printer, and expression parser. Fully designed the type checking system, later extended DSL to support shapes, forces, acceleration, tags, and custom properties. Implemented collision response, redesigned the oncollision feature, and introduced randomized body colours. Improved error messages and contributed to checker, parser, and tokenizer unit tests. Reviewed implementations, ensured codebase consistency, set up GitHub Actions for testing, and resolved a large number of critical bugs across all files.

Contribution: 25%

---

### [Mayank Singh](https://github.com/Mayank-Singh5) — Roll No: 24CS10045
Led the design and implementation of the static analysis system from scratch, establishing a strong foundation for program correctness. Completed and extended a partially implemented tokenizer, and introduced vector arithmetic. Strengthened assignment handling and implemented versatile features across static analysis and code generation, including collision handling, impulse mechanics, and iteration over bodies. Introduced a time-handling feature (dt, time) for more versatile simulations, and improved runtime stability through diagnostics and critical bug fixes

Contribution: 25%

---

### [Rachana Balot](https://github.com/rachanabalot261) — Roll No: 24CS10048
Led the design and implementation of the core DSL pipeline, including the development of the AST structure, the recursive-descent expression parser, and the Python-based collision handling logic. Work involved significantly enhancing the type-checking system to support shapes, tags, and custom properties, alongside establishing an automated GitHub Actions CI pipeline. Contributions extended to high-level project deliverables, including designing the technical presentation, authoring the comprehensive user manual, and drafting the repository’s README.

Contribution: 25%

---

### [Bhargav Sai Raj](https://github.com/bhargavsairajsanke) — Roll No: 24CS10030
Designed and implemented a robust tokenizer from scratch and expanded the core parser to support several new syntax features and complex expressions. I resolved critical bugs within the semantic checker and parsing modules to ensure stable scope resolution and accurate code generation. Additionally, I developed a comprehensive suite of unit tests to verify the integrity of the updated compiler architecture and maintain high reliability across all simulation edge cases in parser.

Contribution: 25%

---

## Project Demo

Unlisted YouTube Video: [Watch here](https://youtu.be/yP_1JEULKLA?si=QSqiusZZgMKQIJsA)

---

## Design Notes

**Why OCaml?** The algebraic data types and pattern matching in OCaml make AST manipulation extremely natural. Each compiler phase is a clean recursive function over the AST type.

**Why Python/Pygame as a target?** Python is readable, cross-platform, and Pygame gives immediate visual feedback without complex build setups. The generated file is intentionally human-readable so users can inspect and learn from it.

**Vector arithmetic** is transpiled to Python list comprehensions to avoid introducing a NumPy dependency. For example, `a + b` on two vectors becomes `[_a + _b for _a, _b in zip(a, b)]`.

**Static analysis before codegen** means the user gets structured error messages in DSL terms, not confusing Python tracebacks from the generated output.# SWE_Project
