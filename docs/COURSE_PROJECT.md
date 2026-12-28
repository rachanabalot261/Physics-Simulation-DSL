# The course project

PhySim was made by a team of four in the Software Engineering Lab at IIT Kharagpur (March and April 2026).
These parts of the team's README are kept here as they were written, without roll numbers and emojis. They
describe the course version, commit `2d82937`. What this fork has changed is in the [README](../README.md),
the language reference is in [LANGUAGE.md](LANGUAGE.md).

The numbers of the user evaluation come from the team's survey. The answers themselves are not in this
repository, so nobody can check them here.

## Overview

PhySim gives you a declarative way to specify a physics world. Instead of writing boilerplate Pygame loops and collision math by hand, you describe *what* exists and *what forces act* — PhySim handles the rest.

**What you get out of the box:**

- Rigid body simulation with Euler integration
- Circle–circle, rectangle–rectangle, and circle–rectangle elastic collision response
- Declarative force functions (gravity, drag, custom field forces, etc.)
- A static type checker and semantic analyser that catches errors *before* the simulation runs
- Direct transpilation to clean, runnable Python + Pygame code
- A real-time animated visualisation window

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

## Target Users

This DSL is designed for:

- **Students & Educators**  
  Quickly create and visualize physics simulations without heavy programming overhead  

- **Researchers & Prototypers**  
  Rapidly test ideas and experiment with physical systems  

- **Game / Engine Developers**  
  Define custom physics behaviors using a high-level, expressive syntax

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
| **Custom body properties** | Prioritised | High demand; useful for many simulations. |
| **Body Grouping & Iteration** | Prioritised | Enables complex scene composition and batch control. |
| **Improvement in Error Messages** | Prioritised | Important for user to quickly debug the program. |
| **Rotation/Spinning Bodies** | Out of scope | Requires things beyond the current DSL scope. |
| **Live Runtime Input** | Out of scope | Contradicts the declarative, compile-time language model. |

**Overall User Rating: 4.4 / 5.0**

## Team Contributions

### [Palaksh Goyal](https://github.com/Palaksh100)
Served as team lead while contributing extensively to core system design and implementation. Developed key components including the AST structure, AST printer, and expression parser. Fully designed the type checking system, later extended DSL to support shapes, forces, acceleration, tags, and custom properties. Implemented collision response, redesigned the oncollision feature, and introduced randomized body colours. Improved error messages and contributed to checker, parser, and tokenizer unit tests. Reviewed implementations, ensured codebase consistency, set up GitHub Actions for testing, and resolved a large number of critical bugs across all files.

Contribution: 25%

### [Mayank Singh](https://github.com/Mayank-Singh5)
Led the design and implementation of the static analysis system from scratch, establishing a strong foundation for program correctness. Completed and extended a partially implemented tokenizer, and introduced vector arithmetic. Strengthened assignment handling and implemented versatile features across static analysis and code generation, including collision handling, impulse mechanics, and iteration over bodies. Introduced a time-handling feature (dt, time) for more versatile simulations, and improved runtime stability through diagnostics and critical bug fixes

Contribution: 25%

### [Rachana Balot](https://github.com/rachanabalot261)
Led the design and implementation of the core DSL pipeline, including the development of the AST structure, the recursive-descent expression parser, and the Python-based collision handling logic. Work involved significantly enhancing the type-checking system to support shapes, tags, and custom properties, alongside establishing an automated GitHub Actions CI pipeline. Contributions extended to high-level project deliverables, including designing the technical presentation, authoring the comprehensive user manual, and drafting the repository’s README.

Contribution: 25%

### [Bhargav Sai Raj](https://github.com/bhargavsairajsanke)
Designed and implemented a robust tokenizer from scratch and expanded the core parser to support several new syntax features and complex expressions. I resolved critical bugs within the semantic checker and parsing modules to ensure stable scope resolution and accurate code generation. Additionally, I developed a comprehensive suite of unit tests to verify the integrity of the updated compiler architecture and maintain high reliability across all simulation edge cases in parser.

Contribution: 25%

## Project Demo

Unlisted YouTube Video: [Watch here](https://youtu.be/yP_1JEULKLA?si=QSqiusZZgMKQIJsA)

Gravity with a static floor:

https://github.com/user-attachments/assets/a06a875c-2333-45cf-9f4f-cd97df1e6161

Conditional thrust (rocket):

https://github.com/user-attachments/assets/f1e83b1d-dd9c-42db-8ee3-d1bee237f5cb

Solar system:

https://github.com/user-attachments/assets/f516ee13-79cb-42b3-9854-d92a5dbcd9c5

## Design Notes

**Why OCaml?** The algebraic data types and pattern matching in OCaml make AST manipulation extremely natural. Each compiler phase is a clean recursive function over the AST type.

**Why Python/Pygame as a target?** Python is readable, cross-platform, and Pygame gives immediate visual feedback without complex build setups. The generated file is intentionally human-readable so users can inspect and learn from it.

**Vector arithmetic** is transpiled to Python list comprehensions to avoid introducing a NumPy dependency. For example, `a + b` on two vectors becomes `[_a + _b for _a, _b in zip(a, b)]`.

**Static analysis before codegen** means the user gets structured error messages in DSL terms, not confusing Python tracebacks from the generated output.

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
