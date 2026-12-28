"""Compare simulations with exact solutions and print the errors.

    python3 tools/physics.py

Build the compiler first (dune build). Three ways to do one step of the length dt:
  explicit      move with the old velocities, then change the velocities.
                PhySim does not offer it; here it only shows the difference.
  euler         change the velocities, then move with the new ones (the default)
  verlet        change the velocities by one half before and one half after the
                move (physim --integrator verlet)
"""

import math
import subprocess
import tempfile
from pathlib import Path

import headless

ROOT = Path(__file__).parent.parent
COMPILER = ROOT / "_build" / "default" / "bin" / "main.exe"
METHODS = ("explicit", "euler", "verlet")

FREE_FALL = """
body ball { mass = 2.0 pos = (400.0, 500.0) vel = (0.0, 0.0) shape = circle(5.0) }
force { (b) { (0.0, -98.0 * b.mass) } }
run { steps = 1e6 dt = DT }
"""

SPRING = """
k = 4.0
middle = (400.0, 300.0)
body ball { mass = 1.0 pos = (500.0, 300.0) vel = (0.0, 0.0) shape = circle(5.0) }
force { (b) { (middle - b.pos) * k } }
run { steps = 1e6 dt = DT }
"""

# An ellipse with the half axis a = 150 px. One round takes 4 s.
TWO_STARS = """
G = 4.0 * 3.141592653589793 ^ 2.0 * 150.0 ^ 3.0 / 4.0 ^ 2.0 / 4.0
v = (G * 4.0 / 150.0 / 3.0) ^ 0.5
body heavy { mass = 3.0 pos = (343.75, 300.0) vel = (0.0, -v / 4.0) shape = circle(9.0) }
body light { mass = 1.0 pos = (568.75, 300.0) vel = (0.0, 3.0 * v / 4.0) shape = circle(5.0) }
force {
  (b) { (light.pos - b.pos) * (G * b.mass * light.mass / mag(light.pos - b.pos) ^ 3.0) }
  targets = (heavy)
}
force {
  (b) { (heavy.pos - b.pos) * (G * b.mass * heavy.mass / mag(heavy.pos - b.pos) ^ 3.0) }
  targets = (light)
}
run { steps = 1e6 dt = DT }
"""


def simulate(source, method, seconds, after_step, dt=0.016):
    """Compile the program and call after_step(time, names) after each step."""
    with tempfile.TemporaryDirectory() as folder:
        program = Path(folder) / "scene.phys"
        program.write_text(source.replace("DT", str(dt)))
        python = Path(folder) / "scene.py"
        command = [COMPILER, "--no-run", "-o", python, program]
        if method == "verlet":
            command += ["--integrator", "verlet"]
        subprocess.run(command, check=True, stdout=subprocess.DEVNULL)
        if method == "explicit":  # swap the two lines
            change = "    _change_velocities(_dynamic, dt)\n"
            move = "    _move(_dynamic, dt)\n"
            text = python.read_text()
            assert change + move in text
            python.write_text(text.replace(change + move, move + change))
        steps = round(seconds / dt)
        headless.run(python, steps, lambda _, names: after_step(names["time"], names))


def free_fall_error(method, dt=0.016):
    """Distance from y = 500 - g t^2 / 2 after two seconds."""
    y = 0.0

    def after_step(time, names):
        nonlocal y
        y = names["ball"].pos[1] - (500.0 - 98.0 * time**2 / 2)

    simulate(FREE_FALL, method, 2.0, after_step, dt)
    return abs(y)


def spring_errors(method, seconds=10 * math.pi, dt=0.016):
    """Largest distance from x = 100 cos(2 t), and largest change of the energy."""
    distance = energy = 0.0

    def after_step(time, names):
        nonlocal distance, energy
        ball = names["ball"]
        x = ball.pos[0] - 400.0
        distance = max(distance, abs(x - 100.0 * math.cos(2.0 * time)))
        now = ball.vel[0] ** 2 / 2 + 4.0 * x**2 / 2
        energy = max(energy, abs(now / 20000.0 - 1.0))

    simulate(SPRING, method, seconds, after_step, dt)
    return distance, energy


def orbit_errors(method, seconds=80.0, dt=0.016):
    """Largest change of the energy, and of the momentum compared to m * v."""
    first = None
    energy = momentum = 0.0

    def after_step(_time, names):
        nonlocal first, energy, momentum
        stars = names["heavy"], names["light"]
        speed2 = [s.vel[0] ** 2 + s.vel[1] ** 2 for s in stars]
        distance = math.dist(stars[0].pos, stars[1].pos)
        now = sum(s.mass * v / 2 for s, v in zip(stars, speed2))
        now -= names["G"] * stars[0].mass * stars[1].mass / distance
        total = [sum(s.mass * s.vel[i] for s in stars) for i in (0, 1)]
        first = first or now
        energy = max(energy, abs(now / first - 1.0))
        momentum = max(momentum, math.hypot(*total) / (names["v"] * 0.75))

    simulate(TWO_STARS, method, seconds, after_step, dt)
    return energy, momentum


def figure_eight_error(method, dt=0.016):
    """Largest distance of a star from its start, after one round."""
    period = 6.32591398
    source = (ROOT / "examples" / "figure_eight.phys").read_text()
    source = source.replace("dt = 0.016", "dt = DT")
    start = {}
    error = 0.0

    def after_step(_time, names):
        nonlocal error
        if not start:
            p, v, c = names["p"], names["v"], names["center"]
            start["gold"] = [c[0] + p[0], c[1] + p[1]], [v[0] / 2, v[1] / 2]
            start["blue"] = [c[0] - p[0], c[1] - p[1]], [v[0] / 2, v[1] / 2]
            start["red"] = c, [-v[0], -v[1]]
        error = max(math.dist(b.pos, start[b.name][0]) for b in names["_bodies"])

    # a step that fits into the period a whole number of times
    simulate(source, method, period, after_step, period / round(period / dt))
    return error


def main():
    rows = [
        ("free fall, 2 s: error of the height", "px", free_fall_error),
        ("spring, 10 rounds: largest error of the place", "px", lambda m: spring_errors(m)[0]),
        ("spring, 10 rounds: largest change of the energy", "%", lambda m: spring_errors(m)[1]),
        ("two stars, 1 round: largest change of the energy", "%", lambda m: orbit_errors(m, 4.0)[0]),
        ("two stars, 20 rounds: largest change of the energy", "%", lambda m: orbit_errors(m)[0]),
        ("figure eight, 1 round: distance from the start", "px", figure_eight_error),
    ]
    print(f"{'dt = 0.016 s':52}" + "".join(f"{method:>13}" for method in METHODS))
    for title, unit, measure in rows:
        factor = 100 if unit == "%" else 1
        cells = [f"{factor * measure(method):.3g} {unit}" for method in METHODS]
        print(f"{title:52}" + "".join(f"{cell:>13}" for cell in cells))
    print(f"\ntwo stars, 20 rounds: change of the momentum {orbit_errors('euler')[1]:.1g}")
    for method in ("euler", "verlet"):
        ratio = spring_errors(method)[0] / spring_errors(method, dt=0.008)[0]
        print(f"spring, {method}: the error is {ratio:.1f} times smaller with half the step")


if __name__ == "__main__":
    main()
