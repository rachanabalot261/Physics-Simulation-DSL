What the compiler says about typical mistakes. Each program is written to a file
and checked. A line that starts with "$" is a command, the lines below it are its
exact output.

  $ check() { cat > scene.phys; physim --check scene.phys; }

A misspelled variable:

  $ check <<END
  > gravity = -9.8
  > body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
  > force {
  >   (b) { (0.0, gravty * b.mass) }
  > }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:4:15: error: Force #1: 'gravty' is used before it was declared. Did you mean 'gravity'?
   4 |   (b) { (0.0, gravty * b.mass) }
     |               ^^^^^^
  1 error: no Python program was written.
  [1]

A misspelled property:

  $ check <<END
  > body ball { pos = (400.0, 300.0) shape = circle(10.0) energy = 5.0 }
  > run { steps = 100 dt = 0.016 }
  > print(ball.enregy)
  > END
  scene.phys:3:12: error: Body 'ball' has no property 'enregy'. Did you mean 'energy'?
   3 | print(ball.enregy)
     |            ^^^^^^
  1 error: no Python program was written.
  [1]

A misspelled statement:

  $ check <<END
  > run { steps = 100 dt = 0.016 }
  > pint("hello")
  > END
  scene.phys:2:1: error: 'pint' is not a statement, and no '=' follows it. Did you mean 'print'?
   2 | pint("hello")
     | ^^^^
  1 error: no Python program was written.
  [1]

A misspelled field. The message is about the body, because "mas" could also be a
property of its own:

  $ check <<END
  > body ball { mas = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:1:6: error: Body 'ball' has no 'mass', but it has 'vel'. A moving body needs both, a fixed body neither. Did you mean 'mass' instead of 'mas'?
   1 | body ball { mas = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
     |      ^^^^
  1 error: no Python program was written.
  [1]

A function that does not exist:

  $ check <<END
  > run { steps = 100 dt = 0.016 }
  > print(sqrt(2.0))
  > END
  scene.phys:2:7: error: There is no function 'sqrt'. There are only mag, polar_to_rec, rec_to_polar.
   2 | print(sqrt(2.0))
     |       ^^^^
  1 error: no Python program was written.
  [1]

"=" instead of "==":

  $ check <<END
  > score = 0.0
  > run { steps = 100 dt = 0.016 }
  > if score = 10.0 { print("won") }
  > END
  scene.phys:3:10: error: '=' can't follow a value. To compare two values, write '=='.
   3 | if score = 10.0 { print("won") }
     |          ^
  1 error: no Python program was written.
  [1]

A number and a vector can't be added. The message shows the smallest wrong part,
not the whole expression:

  $ check <<END
  > body ball { pos = (400.0, 300.0) shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > print(2.0 * mag(ball.pos + 1.0) - 3.0)
  > END
  scene.phys:3:17: error: run block: type error in print expression: '+' needs two numbers or two vectors, but got vector and number.
   3 | print(2.0 * mag(ball.pos + 1.0) - 3.0)
     |                 ^^^^^^^^^^^^^^
  1 error: no Python program was written.
  [1]

A force must be a vector:

  $ check <<END
  > body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
  > force { (b) { -9.8 * b.mass } }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:2:15: error: Force #1: must return (num, num), but got number.
   2 | force { (b) { -9.8 * b.mass } }
     |               ^^^^^^^^^^^^^
  1 error: no Python program was written.
  [1]

A mass of zero, also if it comes from a variable:

  $ check <<END
  > m = 1.0 - 1.0
  > body ball { mass = m pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:2:20: error: Body 'ball': mass must be positive.
   2 | body ball { mass = m pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
     |                    ^
  1 error: no Python program was written.
  [1]

The engine moves the bodies, a program can't:

  $ check <<END
  > body ball { pos = (400.0, 300.0) shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > ball.pos = (0.0, 0.0)
  > END
  scene.phys:3:6: error: Cannot assign to 'ball.pos': 'pos' is a read-only physics field.
   3 | ball.pos = (0.0, 0.0)
     |      ^^^
  1 error: no Python program was written.
  [1]

An unknown target is an error. An unknown tag is only a warning: the program can
run, but the force does nothing.

  $ check <<END
  > body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) tags = ("round") }
  > force { (b) { (1.0, 0.0) } targets = (bal) }
  > force { (b) { (1.0, 0.0) } target_tags = ("rounds") }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:2:39: error: Force #1: target 'bal' is not a declared body. Did you mean 'ball'?
   2 | force { (b) { (1.0, 0.0) } targets = (bal) }
     |                                       ^^^
  scene.phys:3:43: warning: Force #2: no body has the tag "rounds". Did you mean 'round'?
   3 | force { (b) { (1.0, 0.0) } target_tags = ("rounds") }
     |                                           ^^^^^^^^
  1 error: no Python program was written.
  [1]

The parts of a program in the wrong order:

  $ check <<END
  > force { (b) { (0.0, -9.8 * b.mass) } }
  > body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:2:1: error: All bodies must be written before the first force.
   2 | body ball { mass = 1.0 pos = (400.0, 300.0) vel = (0.0, 0.0) shape = circle(10.0) }
     | ^^^^
  1 error: no Python program was written.
  [1]

  $ check <<END
  > body ball { pos = (400.0, 300.0) shape = circle(10.0) }
  > END
  scene.phys:1:56: error: The program has no 'run' block.
   1 | body ball { pos = (400.0, 300.0) shape = circle(10.0) }
     |                                                        ^
  1 error: no Python program was written.
  [1]

A bracket that is not closed:

  $ check <<END
  > body ball { pos = (400.0, 300.0 shape = circle(10.0) }
  > run { steps = 100 dt = 0.016 }
  > END
  scene.phys:1:33: error: Expected ')' but found 'shape'.
   1 | body ball { pos = (400.0, 300.0 shape = circle(10.0) }
     |                                 ^^^^^
  1 error: no Python program was written.
  [1]

A block that is not closed. The place is the end of the last line with text:

  $ check <<END
  > run { steps = 100 dt = 0.016 }
  > if time > 1.0 {
  >   print("late")
  > 
  > END
  scene.phys:3:16: error: Expected '}' but found the end of the program.
   3 |   print("late")
     |                ^
  1 error: no Python program was written.
  [1]

Mistakes that the lexer finds:

  $ check <<END
  > x = 1.2.3
  > END
  scene.phys:1:5: error: '1.2.3' is not a valid number. Does it have more than one decimal point?
   1 | x = 1.2.3
     |     ^^^^^
  1 error: no Python program was written.
  [1]

  $ check <<END
  > run { steps = 100 dt = 0.016 }
  > print("hello)
  > END
  scene.phys:2:7: error: This string is not closed with a double quote (").
   2 | print("hello)
     |       ^^^^^^^
  1 error: no Python program was written.
  [1]

  $ check <<END
  > x = 1.0;
  > END
  scene.phys:1:8: error: Unexpected character ';'. Statements need no ';' between them.
   1 | x = 1.0;
     |        ^
  1 error: no Python program was written.
  [1]

The caret stands in the right place behind a tab and behind letters with more than
one byte:

  $ printf 'run { steps = 100 dt = 0.016 }\n\tprint("höhe", y)\n' | check
  scene.phys:2:17: error: run block: 'y' is used before it was declared.
   2 | 	print("höhe", y)
     | 	              ^
  scene.phys: warning: Program declares no bodies, so nothing will move.
  1 error: no Python program was written.
  [1]

Several mistakes are shown together, in the order of the file:

  $ check <<END
  > body ball { pos = (400.0, 300.0) shape = circle(0.0 - 1.0) restitution = 2.0 }
  > run { steps = 0 dt = 0.016 }
  > foreach (ball) { }
  > END
  scene.phys:1:49: error: Body 'ball': radius must be positive.
   1 | body ball { pos = (400.0, 300.0) shape = circle(0.0 - 1.0) restitution = 2.0 }
     |                                                 ^^^^^^^^^
  scene.phys:1:74: error: Body 'ball': restitution must be between 0 and 1.
   1 | body ball { pos = (400.0, 300.0) shape = circle(0.0 - 1.0) restitution = 2.0 }
     |                                                                          ^^^
  scene.phys:2:15: error: run: 'steps' must be at least 1 (got 0).
   2 | run { steps = 0 dt = 0.016 }
     |               ^
  scene.phys:3:10: error: run block: the name 'ball' is already in use. Choose another one for the loop.
   3 | foreach (ball) { }
     |          ^^^^
  4 errors: no Python program was written.
  [1]

The command line. The folder "generated" is made if it doesn't exist (the course
version stopped with an exception):

  $ echo "run { steps = 1 dt = 0.016 } print(time)" > scene.phys
  $ physim --no-run scene.phys
  scene.phys: warning: Program declares no bodies, so nothing will move.
  Python program written to generated/output.py

A file from an editor on Windows: lines that end with \r\n, and three invisible
bytes at the start:

  $ printf '\357\273\277run { steps = 1 dt = 0.016 }\r\nprint(time)\r\n' > scene.phys
  $ physim --check scene.phys
  scene.phys: warning: Program declares no bodies, so nothing will move.

A file that doesn't exist, and no file at all:

  $ physim --check nothing.phys
  nothing.phys: No such file or directory
  [1]
  $ physim
  Usage: physim [options] FILE.phys
  
  Options:
    --check      Only look for mistakes
    --no-run     Write the Python program, but don't start it
    -o FILE      Where to write the Python program (generated/output.py)
    --print      Show the program as the parser has understood it
    --trails     Draw the way of each moving body
    --integrator {euler|verlet}
                 How to compute each step (semi-implicit Euler)
    -help        Display this list of options
    --help       Display this list of options
  [2]
