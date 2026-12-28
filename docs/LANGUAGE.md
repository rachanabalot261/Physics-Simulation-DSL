# PhySim language reference

This is the reference that the team wrote for the course README. This fork has corrected it where
it did not match the compiler; the [last section](#corrections-to-the-course-text) lists the changes.

- [Program structure](#program-structure)
- [Bodies](#bodies)
- [Forces](#forces)
- [The run block](#the-run-block)
- [Expressions](#expressions)
- [Statements](#statements)
- [Type system](#type-system)
- [Static analysis](#static-analysis)
- [Errors while the program runs](#errors-while-the-program-runs)
- [What happens in one step](#what-happens-in-one-step)
- [Limits](#limits)

## Program structure

A PhySim program has these parts, always in this order:

```
<window width> <window height>   # optional, defaults to 800 600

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

- A comment starts with `#` and ends with the line.
- A name starts with a letter; after it come letters, digits and `_`.
- Line breaks and spaces between words have no meaning. A string must end on the line where it begins.
- A value can only use what stands before it: a global variable can use the global variables above it,
  a body can use all global variables and the bodies above it.

## Bodies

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
| `pos` | yes | vector | Initial position `(x, y)` of the center in pixels; `y` points upwards |
| `shape` | yes | shape | `circle(radius)` or `box(width, height)` |
| `mass` | dynamic bodies | number | Mass in simulation units, greater than 0 |
| `vel` | dynamic bodies | vector | Initial velocity `(vx, vy)` in pixels per second |
| `restitution` | no | number from 0 to 1 | Bounciness: 0 is inelastic, 1 is perfectly elastic. Defaults to `1.0`. In a collision, the average of both bodies counts |
| `tags` | no | list of strings | Labels for `hastag` and `target_tags` |
| `<name> = <expr>` | no | any | Custom property, can be read and changed while the program runs |

**Body types** follow from the fields:

- With `mass` and `vel`, the body is **dynamic** (it moves under forces).
- Without both, it is **static** (it never moves, like a wall).

Giving `mass` without `vel` or `vel` without `mass` is an error. If a field is given twice, the last
value counts and the compiler prints a warning.

## Forces

Forces are functions that are applied to bodies in every simulation step. They are written as
**lambda expressions** that receive a body and must return a 2D force vector `(fx, fy)`.

```
force {
    (b) { (0.0, -9.8 * b.mass) }   # gravity
    targets = (ball1, ball2)       # optional: apply only to these bodies
}

force {
    (b) { (0.0, -9.8 * b.mass) }
    target_tags = ("heavy")        # optional: apply to all bodies with one of these tags
}
```

- Without `targets` and `target_tags`, the force acts on **all dynamic bodies**.
- With both (in this order), it acts on the bodies that are named or have one of the tags.
- The tags are compared once, when the program starts.
- Inside the lambda, `time` and `dt` are available as numbers.

## The run block

The run block defines how long the simulation runs and at what resolution.

```
run {
    steps = 3000.0
    dt    = 0.016
}
```

| Field | Type | Description |
|---|---|---|
| `steps` | number, at least 1 | Number of simulation steps |
| `dt` | number greater than 0 | Length of a step in seconds. The steps are shown in real time: about 60 per second with `0.016` |

Both must be plain numbers or calculations with numbers (`10.0 / 0.016`), without variables.

Statements **after** the closing `}` of the run block are executed once in every step
(see [Statements](#statements)).

## Expressions

### Literals

| Syntax | Type | Example |
|---|---|---|
| Number | number | `9.8`, `3.14e2`, `5` |
| Boolean | boolean | `true`, `false` |
| String | string | `"hello"`, with `\"`, `\\`, `\n` and `\t` |
| 2D vector | vector | `(1.0, 2.0)` |

### Arithmetic

| Operator | Types | Result |
|---|---|---|
| `+`, `-` | number, number | number |
| `+`, `-` | vector, vector | vector |
| `*` | number, number | number |
| `*` | number, vector or vector, number | vector (scalar multiplication) |
| `/` | number, number | number |
| `/` | vector, number | vector |
| `^` | number, number | number (power) |
| `-` (sign) | number or vector | negation |

### Comparison and logic

```
a > b    a >= b    a < b    a <= b    a == b    a != b
a and b    a or b    not a
```

`==` and `!=` compare two values of the same type. Two bodies are equal only if they are the same body.

### What binds tighter

From tight to loose:

1. `.field`, functions, brackets
2. sign `-`, `+`
3. `^` (from right to left: `2 ^ 3 ^ 2` is `2 ^ 9`)
4. `*`, `/`
5. `+`, `-`
6. comparisons
7. `not`
8. `and`
9. `or`
10. `if ... then ... else ...`

The sign binds tighter than the power: `-2 ^ 2` is `(-2) ^ 2 = 4`. In most other languages it is -4.

### Conditional expression

```
if <condition> then <expr> else <expr>
```

### Fields of a body

| Field | Type | Notes |
|---|---|---|
| `b.pos` | vector | Position |
| `b.vel` | vector | Velocity |
| `b.mass` | number | Mass (0 for a static body) |
| `b.radius` | number | Circle only |
| `b.width`, `b.height` | number | Box only |
| `b.force` | vector | Sum of all forces in this step (dynamic only) |
| `b.accel` | vector | Acceleration in this step (dynamic only) |
| `b.<name>` | any | Custom property |

`.x` and `.y` give the parts of any vector: `b.pos.x`, `(a - b).y`.

### Tags

```
b.hastag("heavy")    # a boolean
```

### Vector functions

| Function | Input | Output | Description |
|---|---|---|---|
| `mag(v)` | vector | number | Length of the vector |
| `polar_to_rec(r, angle)` | two numbers or a vector | vector | Polar to Cartesian, angle in radians |
| `rec_to_polar(x, y)` | two numbers or a vector | vector | Cartesian to polar: `(r, angle)` |

## Statements

These are valid after `run { ... }`. They run in every step, after the bodies have moved and bounced.

### Variable assignment

```
x = 3.14 * ball.mass
```

A global variable keeps its value from step to step. It can get new values, but not another type.
A variable that is first used inside a block ends with that block.

### Property assignment

```
ball.energy = ball.energy - 10.0
```

Only custom properties of a declared body can get new values. The physics fields (`pos`, `vel`,
`mass`, `radius`, `width`, `height`, `force`, `accel`) are **read-only**.

### Conditional

```
if ball.pos.y < 0.0 {
    print(ball.pos)
} else {
    print("in bounds")
}
```

There is no `else if`; write a second `if` inside the `else` block.

### Print

```
print(ball.pos, ball.vel)
print("time:", time)
```

Numbers are printed with three digits after the point, a body with its name.

### ForEach

Goes through all bodies. An optional condition selects some of them:

```
foreach (b) {
    print(b.pos)
}

foreach (b, b.hastag("player")) {
    print("player at:", b.pos)
}
```

The name of the loop variable must be new.

### Impulse

Changes the velocity of a dynamic body at once, by impulse / mass. It has no effect on a static body.

```
impulse(ball, (0.0, 500.0))
```

### On collision

Executes a block if two bodies have hit each other in this step:

```
oncollision(ball, wall) {
    print("hit!")
}
```

Bodies that touch but already move apart don't count.

## Type system

The checker finds the types of all expressions. No types are written in a program.

| Type | Description |
|---|---|
| `number` | Floating-point value |
| `vector` | Two numbers `(x, y)` |
| `body` | A declared body |
| `boolean` | `true` or `false` |
| `string` | Text |

A loop variable or the parameter of a force can stand for several bodies. It has a property if at least
one of these bodies declares it, and the property must have the same type in all of them.

## Static analysis

Before generating any code, the checker looks for **errors** and **warnings**. Every message shows the
line and a mark below the wrong part. For a misspelled name it suggests the nearest known name.

**Errors (no Python program is written):**

- Unknown name, or a name that is used before its declaration
- Wrong types in assignments, conditions, force return values, impulses and all other expressions
- A variable or property that would change its type
- Force `targets` with a name that is not a body
- Two bodies, or a body and a global variable, with the same name
- A loop variable whose name is already in use
- A reserved word as the name of a body or variable (Python keywords and some others, such as `list`,
  `type`, `screen`, `font`)
- Body without `pos` or `shape`, or with only one of `mass` and `vel`
- `mass`, `radius`, `width` or `height` that is not positive, `restitution` outside of 0 to 1
- Window size outside of 1 to 16384 pixels, `steps` less than 1, `dt` not positive
- `radius` of a box, `width` or `height` of a circle, `force` or `accel` of a static body
- Division by zero, if the divisor is a constant
- Assignment to a read-only field

**Warnings (the program is written):**

- No bodies at all
- Assignment to a property that the body has not declared
- A field or property given twice
- A property with the name of a built-in field, such as `radius` (it could never be read)
- `target_tags` with a tag that no body has, `targets` with a static body

## Errors while the program runs

Some mistakes only show up during the simulation. The program then stops and names the line of the
PhySim file, not of the Python file:

```
scene.phys:7: error at time 0.016: float division by zero
```

This happens for a division by zero, for the root of a negative number, for numbers that are too large,
and if a body has no property with the name that is asked for.

## What happens in one step

1. All forces on each dynamic body are added up: `accel = force / mass`.
2. The velocities change: `vel = vel + accel * dt`.
3. The bodies move with their new velocities: `pos = pos + vel * dt`.
   This is the semi-implicit Euler method. With `--integrator verlet`, one half of step 2 is done before
   the move and the other half after it, with the forces at the new place. That is more exact, above all
   for forces that only depend on the place (gravity, springs): half the step gives a quarter of the error.
   With drag, half the step gives half the error, as with the default.
4. Bodies that overlap are pushed apart and bounce. There is no friction and no rotation.
5. The statements after the run block are executed.
6. The picture is drawn. Floors and walls (static boxes) are grey, the other bodies get ten colours in turn.

## Limits

- Expressions can be nested 90 levels deep, blocks 15 levels, and a program can have 50,000 words and
  symbols. Python itself can't read programs that are nested much deeper.
- Bodies are not drawn if they are further than 100,000 pixels away or larger than that.
- Fast bodies can pass through a wall. A circle is always stopped if it moves less in one step than the
  thickness of the wall plus its radius; a box, if it moves less than half of both thicknesses together.
  For a wall of 20 px and `dt = 0.016`, that is 1875 px/s for a circle with radius 10 and 1250 px/s for a
  box of 20 px. A smaller `dt` helps.

## Corrections to the course text

- `target_tags`: the text was right, the compiler was not; it applied the force to all dynamic bodies.
- New: what binds tighter, the rules for names and for the order of declarations, string escapes, run-time
  errors, the order of events in a step, limits.
- The step is semi-implicit Euler. The course text said only "Euler".
- Colours: the text said blue for dynamic and grey for static bodies, but all colours were random.
- Generated code: bodies are Python objects now, not dictionaries, and vectors are added by small functions
  instead of list comprehensions.
