"""Tests that run generated programs with Python and pygame, without a window.

    dune build
    python3 test/test_generated.py

The other tests (dune runtest) look at the compiler alone. PROGRAMS=2000 runs
more random programs, SEED=7 other ones.
"""

import contextlib
import io
import math
import os
import random
import re
import subprocess
import symtable
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
sys.path[:0] = [str(ROOT / "tools"), str(ROOT / "lib")]

import headless  # noqa: E402
import physics  # noqa: E402
import runtime  # noqa: E402

COMPILER = ROOT / "_build" / "default" / "bin" / "main.exe"
WRITE_PROGRAMS = ROOT / "_build" / "default" / "test" / "write_programs.exe"

# most tests only need these three parts
BALL = """
body ball {
  mass = 2.0 pos = (400.0, 300.0) vel = (10.0, 0.0) shape = circle(10.0)
  tags = ("round") energy = 5.0 side = (1.0, 2.0)
}
"""
FLOOR = "body floor { pos = (400.0, 10.0) shape = box(800.0, 20.0) }\n"
RUN = "run { steps = 100 dt = 0.016 }\n"


def printed(python, steps):
    """Run a generated program and return the lines that it prints."""
    output = io.StringIO()
    with contextlib.redirect_stdout(output):
        headless.run(python, steps)
    return output.getvalue().splitlines()


class ProgramTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.folder = Path(folder.name)

    def compile(self, source, *options):
        """Compile a program that must be correct; return the Python file."""
        (self.folder / "test.phys").write_text(source, encoding="utf-8")
        result = subprocess.run(
            [COMPILER, "--no-run", "-o", "test.py", *options, "test.phys"],
            cwd=self.folder,
            capture_output=True,
            text=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        return self.folder / "test.py"

    def check(self, source, *expected, steps=1):
        self.assertEqual(printed(self.compile(source), steps), list(expected))

    def error(self, source):
        """The message of a program that stops with an error."""
        self.compile(source)
        command = [sys.executable, ROOT / "tools" / "headless.py", "test.py", "5"]
        result = subprocess.run(
            command, cwd=self.folder, capture_output=True, text=True
        )
        self.assertEqual(result.returncode, 1)
        return result.stderr


class Repairs(ProgramTest):
    """Each of these programs did something wrong in the course version."""

    def test_target_tags_choose_the_bodies(self):
        # the force acted on all bodies
        self.check(
            BALL
            + BALL.replace("ball", "other").replace("round", "x").replace("300", "90")
            + 'force { (b) { (0.0, -100.0) } target_tags = ("round") }\n'
            + RUN
            + "print(ball.vel, other.vel)",
            "[10.000, -0.800] [10.000, 0.000]",
        )

    def test_vector_in_a_property(self):
        # "side * 2.0" doubled the list, "side + side" joined two lists
        self.check(
            BALL + RUN + "print(ball.side * 2.0, ball.side + ball.side, ball.side / 2.0)",
            "[2.000, 4.000] [2.000, 4.000] [0.500, 1.000]",
        )

    def test_vector_from_an_if_or_a_function(self):
        self.check(
            BALL
            + RUN
            + "a = if time > 1.0 then (1.0, 2.0) else (3.0, 4.0)\n"
            + "b = polar_to_rec(1.0, 0.0)\n"
            + "print(a * 2.0, b * 2.0)",
            "[6.000, 8.000] [2.000, 0.000]",
        )

    def test_stored_position_does_not_move_with_the_body(self):
        # "old" was the same list as ball.pos, so the difference was always zero
        self.check(
            "old = (0.0, 0.0)\n" + BALL + RUN + "print(ball.pos - old)\nold = ball.pos",
            "[400.160, 300.000]",
            "[0.160, 0.000]",
            steps=2,
        )

    def test_two_bodies_with_one_start_velocity(self):
        # both bodies shared one list, so each got the forces of both
        two = BALL.replace("(10.0, 0.0)", "start")
        self.check(
            "start = (10.0, 0.0)\n"
            + two
            + two.replace("ball", "other").replace("300", "90")
            + "force { (b) { (0.0, -100.0) } }\n"
            + RUN
            + "print(ball.vel, other.vel, start)",
            "[10.000, -0.800] [10.000, -0.800] [10.000, 0.000]",
        )

    def test_all_digits_of_a_number(self):
        self.check("g = 123456.789\n" + BALL + RUN + "print(g)", "123456.789")

    def test_strings(self):
        # quotes, backslashes and line breaks gave a Python syntax error
        self.check(
            BALL + RUN + r'print("say \"hi\" C:\\new é")' + "\n" + r'print("a\nb\tc")',
            'say "hi" C:\\new é',
            "a",
            "b\tc",
        )

    def test_print_shows_booleans_and_bodies(self):
        self.check(BALL + RUN + "print(true, 1.0 > 2.0, ball)", "true false ball")

    def test_empty_blocks(self):
        self.check(
            BALL + FLOOR + RUN + "if time > 1.0 { } else { }\noncollision(ball, floor) { }"
        )

    def test_names_that_python_uses(self):
        self.check(
            "max = 1.0\nlength = 2.0\nstep = 3.0\npygame_1 = 4.0\nabs = 5.0\n"
            + BALL.replace("ball", "math")
            + "force { (min) { (min.mass, 0.0) } }\n"
            + RUN
            + "print(max, length, step, pygame_1, abs, mag(math.side), polar_to_rec(1, 0))",
            "1.000 2.000 3.000 4.000 5.000 2.236 [1.000, 0.000]",
        )

    def test_fast_ball_and_thick_wall(self):
        # 14.4 px in each step, a wall of 20 px: if the centre came to lie inside
        # the wall, the ball went through (4 of these 15 did)
        balls = "".join(
            f"body b{i} {{ mass = 1.0 pos = ({100 + i}, {30 * i + 30})"
            " vel = (900.0, 0.0) shape = circle(10.0) }\n"
            for i in range(15)
        )
        wall = "body wall { pos = (400.0, 300.0) shape = box(20.0, 900.0) }\n"
        speeds = ", ".join(f"b{i}.vel.x" for i in range(15))
        source = balls + wall + RUN + f"if time > 0.63 {{ print({speeds}) }}"
        self.check(source, " ".join(["-900.000"] * 15), steps=40)

    def test_static_body_never_gets_a_velocity(self):
        # it had the mass 1e12, so that each hit gave it a little speed
        self.check(
            BALL.replace("(10.0, 0.0)", "(0.0, -900.0)")
            + FLOOR
            + RUN
            + "if ball.vel.y > 0.0 { print(floor.vel == (0.0, 0.0)) }",
            "true",
            steps=19,
        )

    def test_very_heavy_body_and_static_body(self):
        # compared with 1e12, this ball was heavier than the floor and pushed it
        source = (
            BALL.replace("2.0 pos", "1e15 pos").replace("(10.0, 0.0)", "(0.0, -900.0)")
            + FLOOR
            + RUN
            + "if ball.vel.y > 0.0 { print(ball.vel, floor.vel) }"
        )
        self.check(source, "[0.000, 900.000] [0.000, 0.000]", steps=19)

    def test_body_that_is_far_away(self):
        self.check(BALL.replace("400.0", "1e300") + RUN + "print(1.0)", "1.000")

    def test_error_names_the_line_of_the_program(self):
        source = BALL + "force {\n(b) { (1.0 / mag(ball.pos - b.pos), 0.0) } }\n" + RUN
        self.assertRegex(
            self.error(source), r"^test\.phys:7: error at time 0\.016: .*division by zero"
        )

    def test_error_for_the_root_of_a_negative_number(self):
        # gave a complex number
        self.assertRegex(
            self.error(BALL + RUN + "print((0.0 - 8.0) ^ 0.5)"),
            r"^test\.phys:7: error at time 0\.016: ",
        )

    def test_error_for_a_property_that_only_one_body_has(self):
        self.assertIn(
            "test.phys:8: error at time 0.016: body 'floor' has no 'energy'",
            self.error(BALL + FLOOR + RUN + "foreach (b) { print(b.energy) }"),
        )


class Language(ProgramTest):
    def test_targets_and_target_tags_together(self):
        self.check(
            BALL
            + BALL.replace("ball", "other").replace("round", "x").replace("300", "90")
            + 'force { (b) { (0.0, -100.0) } targets = (other, ball)'
            + ' target_tags = ("round") }\n'
            + RUN
            + "print(ball.vel, other.vel)",
            "[10.000, -0.800] [10.000, -0.800]",
        )

    def test_operators_and_print(self):
        self.check(
            BALL + FLOOR + RUN
            + "print(-2 ^ 2, 2 ^ 3 ^ 2, 2 * 3 ^ 2, 7 - 2 - 1, 8 / 4 / 2)\n"
            + "print(not 1 > 2, not true or true, 1 + 2 > 2 and true)\n"
            + "print(floor.mass, ball, ball.pos, ball.vel)",
            "4.000 512.000 18.000 4.000 1.000",
            "true true true",
            "0.000 ball [400.160, 300.000] [10.000, 0.000]",
        )

    def test_if_and_else(self):
        self.check(
            BALL + RUN + 'if time > 0.02 { print("late") } else { print("early") }',
            "early",
            "late",
            "late",
            steps=3,
        )

    def test_impulse(self):
        # the mass is 2; a static body stays where it is
        self.check(
            BALL + FLOOR + RUN
            + "impulse(ball, (4.0, -6.0)) impulse(floor, (4.0, -6.0))\n"
            + "print(ball.vel, floor.vel)",
            "[12.000, -3.000] [0.000, 0.000]",
        )

    def test_deepest_program_that_is_allowed(self):
        # Python can't read more than 200 brackets or 20 loops inside each other
        deep = "1.0"
        for _ in range(88):
            deep = f"({deep} + 1.0)"
        loops = "".join(f"foreach (b{i}) {{ " for i in range(14))
        source = BALL + RUN + f"print({deep})\n{loops} print(b13) {'} ' * 14}"
        self.check(source, "89.000", "ball")


class Window(ProgramTest):
    """What the user sees. Without a window, pygame draws into memory."""

    BACKGROUND = (24, 26, 34)
    YELLOW = (255, 196, 61)
    GREY = (110, 116, 130)

    def colour(self, x, y):
        """The colour at a place of the scene; y points upwards there."""
        screen = headless.pygame.display.get_surface()
        return tuple(screen.get_at((x, screen.get_height() - y)))[:3]

    def test_picture(self):
        headless.run(self.compile(BALL + FLOOR + RUN), 1)
        self.assertEqual(self.colour(400, 300), self.YELLOW)
        self.assertEqual(self.colour(400, 10), self.GREY)
        self.assertEqual(self.colour(400, 100), self.BACKGROUND)

    def test_trails(self):
        # the ball moves 160 px to the right
        source = BALL.replace("(10.0, 0.0)", "(200.0, 0.0)") + RUN
        headless.run(self.compile(source), 50)
        self.assertEqual(self.colour(500, 300), self.BACKGROUND)
        headless.run(self.compile(source, "--trails"), 50)
        self.assertNotEqual(self.colour(500, 300), self.BACKGROUND)
        self.assertEqual(self.colour(600, 300), self.BACKGROUND)

    def test_user_closes_the_window(self):
        events = headless.pygame.event

        def close(step, names):
            events.post(events.Event(headless.pygame.QUIT))

        with self.assertRaises(SystemExit):
            headless.run(self.compile(BALL + RUN), 100, close)


class Examples(ProgramTest):
    def test_all_examples_run(self):
        examples = sorted((ROOT / "examples").glob("*.phys"))
        self.assertGreaterEqual(len(examples), 12)
        for path in examples:
            for method in ("euler", "verlet"):
                with self.subTest(path.name, integrator=method):
                    source = path.read_text(encoding="utf-8")
                    python = self.compile(source, "--trails", "--integrator", method)
                    with contextlib.redirect_stdout(io.StringIO()):
                        self.assertEqual(headless.run(python, 400), 400)

    def test_program_in_the_readme(self):
        readme = (ROOT.parent / "README.md").read_text(encoding="utf-8")
        blocks = re.findall(r"^ *```\n(.*?)^ *```$", readme, re.M | re.S)
        program, message = blocks[:2]
        # the ball falls 465 px with 98 px/s^2: sqrt(2 * 465 / 98) = 3.08 s
        self.assertEqual(printed(self.compile(program), 1000)[0], "bounce at 3.088")
        # the message in the README belongs to the same program with "mas"
        wrong = self.folder / "scene.phys"
        wrong.write_text(program.replace("b.mass", "b.mas"), encoding="utf-8")
        result = subprocess.run(
            [COMPILER, "--check", "scene.phys"],
            cwd=self.folder,
            capture_output=True,
            text=True,
        )
        self.assertIn(textwrap.dedent(message), result.stderr)


class RandomPrograms(unittest.TestCase):
    """What the checker accepts must run, and print the right values."""

    @classmethod
    def setUpClass(cls):
        folder = tempfile.TemporaryDirectory()
        cls.addClassCleanup(folder.cleanup)
        cls.folder = Path(folder.name)
        count, seed = os.environ.get("PROGRAMS", "300"), os.environ.get("SEED", "1")
        subprocess.run([WRITE_PROGRAMS, cls.folder, count, seed], check=True)

    def test_programs_run(self):
        finished = 0
        programs = list(self.folder.glob("run_*.py"))
        for python in programs:
            try:
                printed(python, 30)
                finished += 1
            except (ArithmeticError, ValueError):
                pass  # such as a division by zero: the user gets a message
            except Exception as error:
                source = python.with_suffix(".phys").read_text()
                self.fail(f"{type(error).__name__}: {error} in this program:\n{source}")
        # otherwise the test would say little
        self.assertGreater(finished, len(programs) / 2)

    def test_values(self):
        number = re.compile(r"-?\d+\.\d+")
        for python in self.folder.glob("value_*.py"):
            source = python.with_suffix(".phys").read_text().splitlines()
            statements = [line for line in source if line.startswith("print")]
            expected = python.with_suffix(".txt").read_text()
            actual = "\n".join(printed(python, 1)) + "\n"
            for statement, e, a in zip(
                statements, expected.splitlines(), actual.splitlines()
            ):
                self.assertEqual(number.sub("0", e), number.sub("0", a), statement)
                for x, y in zip(number.findall(e), number.findall(a)):
                    x, y = float(x), float(y)
                    close = math.isclose(x, y, rel_tol=1e-9, abs_tol=0.0011)
                    self.assertTrue(close, f"{statement}: expected {e}, got {a}")
            self.assertEqual(expected.count("\n"), actual.count("\n"))


class Names(ProgramTest):
    def test_list_of_python_names_is_complete(self):
        """A PhySim name must not hide a name that the program itself uses."""
        force = 'force { (b) { b.vel } target_tags = ("round") }\n'
        text = self.compile(BALL + FLOOR + force + RUN).read_text()
        used = set()

        def visit(table):
            for symbol in table.get_symbols():
                if symbol.is_global() or table.get_type() == "module":
                    used.add(symbol.get_name())
            for child in table.get_children():
                visit(child)

        visit(symtable.symtable(text, "test.py", "exec"))
        used = {name for name in used if not name.startswith("_")}
        used -= {"ball", "floor", "time", "dt"}
        codegen = (ROOT / "lib" / "codegen.ml").read_text()
        block = codegen.split("let python_names =")[1].split("]")[0]
        self.assertEqual(used, set(re.findall(r'"(\w+)"', block)))


class Collisions(unittest.TestCase):
    """_contact and _bounce of lib/runtime.py, without a program around them."""

    def body(self, **fields):
        standard = dict(
            name="b", type="dynamic", mass=1.0, pos=[0.0, 0.0], vel=[0.0, 0.0],
            restitution=1.0, shape="circle", radius=10.0,
        )  # fmt: skip
        return runtime._Body(**{**standard, **fields})

    def test_momentum_and_energy(self):
        numbers = random.Random(1)
        bounces = 0
        for _ in range(1000):
            a, b = (
                self.body(
                    mass=numbers.uniform(0.1, 50),
                    vel=[numbers.uniform(-300, 300) for _ in range(2)],
                    pos=[numbers.uniform(-9, 9) for _ in range(2)],
                    shape=numbers.choice(["circle", "box"]),
                    width=16.0,
                    height=12.0,
                    restitution=numbers.choice([0.0, 0.5, 1.0]),
                )
                for _ in range(2)
            )

            def momentum():
                return [a.mass * a.vel[i] + b.mass * b.vel[i] for i in (0, 1)]

            def energy():
                return sum(x.mass * (x.vel[0] ** 2 + x.vel[1] ** 2) / 2 for x in (a, b))

            contact = runtime._contact(a, b, 0.016)
            if contact is None:
                continue
            nx, ny, depth = contact
            self.assertAlmostEqual(math.hypot(nx, ny), 1.0)
            self.assertGreater(depth, 0.0)

            def approach():
                return (a.vel[0] - b.vel[0]) * nx + (a.vel[1] - b.vel[1]) * ny

            old = momentum(), energy(), approach()
            if not runtime._bounce(a, b, *contact):
                continue
            bounces += 1
            for before, after in zip(old[0], momentum()):
                self.assertAlmostEqual(before, after, places=8)
            average = (a.restitution + b.restitution) / 2
            self.assertAlmostEqual(approach(), -average * old[2], places=8)
            if average == 1.0:
                self.assertAlmostEqual(energy() / old[1], 1.0)
            else:
                self.assertLess(energy(), old[1])
        self.assertGreater(bounces, 300)

    def passes_wall(self, step, **fields):
        """Does a body that moves [step] px in 0.016 s get behind a wall of 20 px?"""
        for start in range(20):  # the wall is met at different points of a step
            body = self.body(pos=[start * step / 20, 0.0], vel=[step / 0.016, 0.0], **fields)
            wall = self.body(
                type="static", shape="box", width=20.0, height=600.0, pos=[300.0, 0.0]
            )
            while 0.0 <= body.pos[0] <= 400.0:
                runtime._move([body], 0.016)
                runtime._collide([body, wall], 0.016)
            if body.pos[0] > 400.0:
                return True
        return False

    def test_wall_stops_bodies_up_to_this_speed(self):
        # the limits that docs/LANGUAGE.md states
        for radius in (2.0, 10.0):
            self.assertFalse(self.passes_wall(20.0 + radius, radius=radius))
            self.assertTrue(self.passes_wall(22.0 + radius, radius=radius))
        for size in (4.0, 20.0):
            box = dict(shape="box", width=size, height=size)
            self.assertFalse(self.passes_wall((20.0 + size) / 2 - 0.1, **box))
            self.assertTrue(self.passes_wall((20.0 + size) / 2 + 1.0, **box))

    def test_place_after_a_bounce(self):
        # two circles of 10 and 5 px that overlap by 3 px: each moves 1.5 px
        a = self.body(vel=[100.0, 0.0])
        b = self.body(pos=[12.0, 0.0], radius=5.0)
        self.assertIsNone(runtime._contact(a, self.body(pos=[15.1, 0.0], radius=5.0), 0.016))
        self.assertEqual(runtime._collide([a, b], 0.016), {frozenset((a, b))})
        self.assertEqual((a.pos, b.pos), ([-1.5, 0.0], [13.5, 0.0]))
        # a static body does not move, so the ball goes all the way
        ball = self.body(pos=[0.0, 25.0], vel=[0.0, -100.0])
        floor = self.body(type="static", shape="box", width=400.0, height=40.0)
        runtime._collide([ball, floor], 0.016)
        self.assertEqual((ball.pos, floor.pos), ([0.0, 30.0], [0.0, 0.0]))

    def test_ball_that_starts_inside_a_box_may_leave_it(self):
        ball = self.body(vel=[100.0, 0.0])
        room = self.body(type="static", shape="box", width=500.0, height=500.0)
        self.assertIsNone(runtime._contact(ball, room, 0.016))


class Physics(unittest.TestCase):
    """The numbers in the README come from tools/physics.py."""

    def test_free_fall(self):
        # the default step moves with the speed at its end: g * t * dt / 2 too far
        self.assertAlmostEqual(physics.free_fall_error("euler"), 98 * 2 * 0.016 / 2)
        self.assertLess(physics.free_fall_error("verlet"), 1e-9)

    def test_spring(self):
        distance, energy = physics.spring_errors("euler")
        self.assertLess(distance, 2.0)
        self.assertLess(energy, 0.02)
        distance, energy = physics.spring_errors("verlet")
        self.assertLess(distance, 0.3)
        self.assertLess(energy, 0.0003)

    def test_half_the_step(self):
        def ratio(method):
            whole, _ = physics.spring_errors(method)
            half, _ = physics.spring_errors(method, dt=0.008)
            return whole / half

        self.assertAlmostEqual(ratio("euler"), 2.0, delta=0.3)
        self.assertAlmostEqual(ratio("verlet"), 4.0, delta=0.1)

    def test_two_stars(self):
        for method, limit in (("euler", 0.04), ("verlet", 0.002)):
            first_round, _ = physics.orbit_errors(method, seconds=4.0)
            energy, momentum = physics.orbit_errors(method, seconds=40.0)
            self.assertLess(energy, limit)
            self.assertLess(energy, 1.001 * first_round)  # it does not grow
            self.assertLess(momentum, 1e-12)

    def test_figure_eight(self):
        self.assertLess(physics.figure_eight_error("euler"), 12.0)
        self.assertLess(physics.figure_eight_error("verlet"), 0.2)


if __name__ == "__main__":
    unittest.main()
