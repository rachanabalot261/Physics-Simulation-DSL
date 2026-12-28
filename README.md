# PhySim

PhySim is a small language for 2D physics scenes. Its compiler, written in OCaml, turns a scene into a Python program that shows the simulation in a window.

<p>
  <img height="215" src="docs/images/figure_eight.gif" alt="Three stars that follow each other on an orbit with the shape of an eight">
  <img height="215" src="docs/images/solar_system.gif" alt="Planets and a moon around a sun">
  <img height="215" src="docs/images/pinball.gif" alt="A ball in a pinball machine">
</p>

This is a fork of a course project by four students (Software Engineering Lab, IIT Kharagpur, 2026):
[who did what](#team), [what this fork adds](#added-in-this-fork).

## What it does

A program names the bodies and the forces. The loop over time, collisions and drawing are generated.

```
body ball {
    mass        = 1.0
    pos         = (100.0, 500.0)
    vel         = (40.0, 0.0)
    shape       = circle(15.0)
    restitution = 0.8
}

body floor { pos = (400.0, 10.0) shape = box(800.0, 20.0) }

force { (b) { (0.0, -98.0 * b.mass) } }

run { steps = 1000 dt = 0.016 }

oncollision(ball, floor) { print("bounce at", time) }
```

- Circles and boxes, forces as functions of a body and the time, collisions, tags, own properties, and
  statements that run in every step: see the [language reference](docs/LANGUAGE.md).
- The compiler finds all types by itself and reports mistakes before anything runs:

  ```
  scene.phys:11:31: error: No body here has a property 'mas'. Did you mean 'mass'?
   11 | force { (b) { (0.0, -98.0 * b.mas) } }
      |                               ^^^
  ```
- The result is one Python file that needs only pygame.
- `--integrator verlet` follows orbits and springs more closely than the default, `--trails` draws the paths.

## Run it

You need OCaml 4.14 or newer with opam, and Python 3. On Windows, use WSL
([steps](docs/COURSE_PROJECT.md#windows-setup-guide)).

```bash
git clone https://github.com/rachanabalot261/Physics-Simulation-DSL.git
cd Physics-Simulation-DSL/my-dsl
opam install . --deps-only --with-test
python3 -m venv ../.venv && source ../.venv/bin/activate && pip install pygame==2.6.1
dune build
dune exec physim -- examples/figure_eight.phys --trails --integrator verlet
```

There are 13 scenes in [`my-dsl/examples`](my-dsl/examples). `dune exec physim -- --help` lists all options.

## How it works

```mermaid
flowchart LR
  source[scene.phys] --> lexer[tokenizer.ml]
  lexer -- tokens --> parser[parser.ml]
  parser -- syntax tree --> checker[checker.ml]
  checker -- types --> generator[codegen.ml]
  runtime[runtime.py] --> generator
  generator --> python[output.py]
  checker -. mistakes .-> messages[compile.ml]
```

- `parser.ml` is a recursive-descent parser: one function for each level of operators, and the tree of `ast.ml`.
- `place.ml` remembers beside the tree where each name and expression stands, so messages can point at it.
- `checker.ml` keeps the type of every variable and property in a table and checks each expression against it.
- `codegen.ml` writes the bodies, forces and statements. `runtime.py` is the part that is the same in every
  generated program: vectors, collisions, window.
- `compile.ml` joins the steps and prints the messages; `suggest.ml` finds the nearest known name.

## Tests and results

Run these in `my-dsl`, with the virtual environment from above:

| Command | What it checks |
|---|---|
| `dune runtest` | The team's 153 unit tests, 83 for the rules of the reference, 32 for repaired bugs, the exact text of 20 messages, and 10,000 random or damaged programs, which must all end in a result or in an error with a place |
| `python test/test_generated.py` | All examples and 300 random programs run without a window; 3,000 random expressions must have the value that a second calculation in OCaml gives; momentum and energy in collisions; the picture on the screen; the numbers below |

`python tools/physics.py` compares simulations with exact solutions (one step is 0.016 s):

| Largest error | explicit Euler | default | `--integrator verlet` |
|---|---|---|---|
| Free fall for 2 s, height | 1.57 px | 1.57 px | below 1e-12 px |
| Spring, 10 rounds, place | 173 px | 1.86 px | 0.261 px |
| Spring, 10 rounds, energy | 646 % | 1.63 % | 0.0256 % |
| Two stars, 1 round, energy | 46.7 % | 3.59 % | 0.168 % |
| Two stars, 20 rounds, energy | 86.8 % | 3.59 % | 0.168 % |
| Figure eight, after 1 round, place | 771 px | 11.8 px | 0.191 px |

The default (semi-implicit Euler) is the method of the course version. Explicit Euler is not offered; it is
in the table only to show the difference. The energy error of the other two does not grow with the rounds.
With half the step, the error of the spring gets 2.2 times smaller with the default, 4.0 times with Verlet.

## Limits

- Bodies don't rotate, and there is no friction.
- A very fast body can pass through a thin wall
  ([from which speed](docs/LANGUAGE.md#limits)). All pairs of bodies are compared in every step, so the
  program gets slow with many bodies.
- Some mistakes, such as a division by a variable that is zero, are only found while the simulation runs. It
  then stops and names the line of the PhySim file.

## Team

The course version is commit `2d82937` (March and April 2026). What each person did, from the commits; the
team's own texts are in [COURSE_PROJECT.md](docs/COURSE_PROJECT.md#team-contributions).

- **Palaksh Goyal** (team lead): syntax tree, parser for expressions, much of the type checking, collision response, most unit tests, the examples.
- **Mayank Singh**: first checker and much of its later form, vector arithmetic and the first `oncollision` in the generator, `time` and `dt`.
- **Rachana Balot**: first code generator and the first version in which all parts work together; `else`, loops, impulses, restitution and tags in the parser and generator; access to own properties; error messages of the lexer and parser.
- **Bhargav Sai Raj**: first lexer, first parser for bodies, forces and statements, vector functions in the parser, unit tests of the parser.

## Added in this fork

Rachana Balot, December 2026, with an AI assistant (Claude) as pair programmer. `git diff 2d82937` shows every change.
The team's tests, the syntax tree and the order of the steps are as before, but nearly half of the parser and most lines
of the lexer, checker and generator are new or changed.

- **Messages** with line, column, source line and the nearest known name; the exit code is 1 after an error.
- **Repairs**, each with a test that failed on the course version (`test/test_repairs.ml`, class `Repairs` in `test/test_generated.py`, end of `test/messages.t`):
  - Lexer and parser: unknown characters and open strings ended in an exception, 40,000 brackets in a stack overflow; everything after a stray `}` was ignored; `if (flag) { ... }` was rejected.
  - Checker: it accepted variables that change their type, unknown properties of loop variables and bodies that use later ones, and never ended for a property that uses itself.
  - Generator: `target_tags` had no effect; `old = ball.pos` moved with the ball; numbers were cut to 6 digits; names such as `max` broke the program; fast balls passed through walls that now stop them.
  - Command line: the first run after `git clone` failed, because a folder was missing.
- **New options**: `--check`, `--no-run`, `-o`, `--print`, `--trails`, `--integrator`.
- **Tests** with random programs (`test/test_fuzz.ml`, `test/test_generated.py`) and **tools** to run without a window, measure errors and make GIFs (`tools/`).
- **Examples**: `figure_eight.phys` is new; `binary_star.phys` and `pinball_machine.phys` had wrong start values or walls.

## Licence

The changes of this fork: [MIT](LICENSE). The team has not chosen a licence for the course version.
