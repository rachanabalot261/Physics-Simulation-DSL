import math
import sys
import traceback

try:
    import pygame
except ImportError:
    sys.exit("This program needs pygame: python3 -m pip install pygame")

# This first part is the same in every program that PhySim writes. All its names
# start with "_", which no name in a PhySim program does.


class _Body:
    """One body. Its own property "energy" is stored as "p_energy"."""

    def __init__(self, **fields):
        self.force = [0.0, 0.0]
        self.accel = [0.0, 0.0]
        self.trail = []
        self.__dict__.update(fields)

    def __getattr__(self, field):
        # Python calls this only if the body has no such field.
        name = field[2:] if field.startswith("p_") else field
        raise ValueError(f"body '{self.name}' has no '{name}'")


# ---- vectors: lists of two numbers ----
def _add(a, b):
    return [a[0] + b[0], a[1] + b[1]]


def _subtract(a, b):
    return [a[0] - b[0], a[1] - b[1]]


def _negate(v):
    return [-v[0], -v[1]]


def _scale(v, k):
    return [v[0] * k, v[1] * k]


def _divide(v, k):
    return [v[0] / k, v[1] / k]


def _length(v):
    return (v[0] ** 2 + v[1] ** 2) ** 0.5


def _polar_to_rec(v):
    return [v[0] * math.cos(v[1]), v[0] * math.sin(v[1])]


def _rec_to_polar(v):
    return [_length(v), math.atan2(v[1], v[0])]


# ---- printing and errors ----
def _text(value):
    """How print(...) shows a value."""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, float):
        return f"{value:.3f}"
    if isinstance(value, list):
        return f"[{value[0]:.3f}, {value[1]:.3f}]"
    if isinstance(value, _Body):
        return value.name
    return value


def _report(kind, error, trace):
    """Name the line of the PhySim program, not the line of this file.

    Every line that comes from the PhySim program ends with "# line N"."""
    if not issubclass(kind, (ArithmeticError, ValueError)):
        sys.__excepthook__(kind, error, trace)
        return
    place = _source
    for frame in traceback.extract_tb(trace):
        if "# line " in frame.line:
            place = _source + ":" + frame.line.rsplit("# line ", 1)[1]
    print(f"{place}: error at time {time:.3f}: {error}", file=sys.stderr)


sys.excepthook = _report


# ---- motion ----
def _accelerate(bodies, forces, time):
    """Add up all forces on each body and divide by its mass."""
    for b in bodies:
        b.force = [0.0, 0.0]
    for force, targets in forces:
        for b in targets:
            fx, fy = force(b, time)
            b.force[0] += fx
            b.force[1] += fy
    for b in bodies:
        b.accel = [b.force[0] / b.mass, b.force[1] / b.mass]


def _change_velocities(bodies, dt):
    for b in bodies:
        b.vel[0] += b.accel[0] * dt
        b.vel[1] += b.accel[1] * dt


def _move(bodies, dt):
    for b in bodies:
        b.pos[0] += b.vel[0] * dt
        b.pos[1] += b.vel[1] * dt


def _impulse(body, vector):
    if body.type == "dynamic":
        body.vel[0] += vector[0] / body.mass
        body.vel[1] += vector[1] / body.mass


# ---- collisions ----
def _contact(a, b, dt):
    """Where two bodies overlap: (nx, ny, depth), or None if they don't.

    (nx, ny) has length 1 and points from a to b."""
    if a.shape == "box" and b.shape == "circle":
        contact = _contact(b, a, dt)
        return contact and (-contact[0], -contact[1], contact[2])

    x, y = a.pos
    dx, dy = b.pos[0] - x, b.pos[1] - y

    if a.shape == "box":  # two boxes: push them apart on the shorter way
        depth_x = (a.width + b.width) / 2 - abs(dx)
        depth_y = (a.height + b.height) / 2 - abs(dy)
        if depth_x <= 0 or depth_y <= 0:
            return None
        if depth_x < depth_y:
            return (1.0 if dx > 0 else -1.0), 0.0, depth_x
        return 0.0, (1.0 if dy > 0 else -1.0), depth_y

    reach = a.radius
    if b.shape == "circle":  # two circles
        reach += b.radius
    else:  # a circle and a box: from the centre to the nearest point of the box
        left, right = b.pos[0] - b.width / 2, b.pos[0] + b.width / 2
        bottom, top = b.pos[1] - b.height / 2, b.pos[1] + b.height / 2
        dx = max(left, min(x, right)) - x
        dy = max(bottom, min(y, top)) - y
    distance = (dx * dx + dy * dy) ** 0.5
    if distance > 0:
        if distance >= reach:
            return None
        return dx / distance, dy / distance, reach - distance
    if b.shape == "circle":
        return None

    # The centre is inside the box. If it has crossed a side in this step, the
    # circle was fast and must go back through that side.
    vx, vy = a.vel[0] - b.vel[0], a.vel[1] - b.vel[1]
    crossed = [
        (depth, nx, ny)
        for depth, nx, ny in (
            (x - left, 1.0, 0.0),
            (right - x, -1.0, 0.0),
            (y - bottom, 0.0, 1.0),
            (top - y, 0.0, -1.0),
        )
        if depth < (vx * nx + vy * ny) * dt
    ]
    if not crossed:
        return None
    depth, nx, ny = min(crossed)
    return nx, ny, reach + depth


def _bounce(a, b, nx, ny, depth):
    """Push two bodies apart and let them bounce.

    Returns False if they are already moving apart."""
    speed = (a.vel[0] - b.vel[0]) * nx + (a.vel[1] - b.vel[1]) * ny
    if speed <= 0:
        return False
    # 1 / mass: zero for a static body, as if it were infinitely heavy
    light_a = 1 / a.mass if a.type == "dynamic" else 0.0
    light_b = 1 / b.mass if b.type == "dynamic" else 0.0
    restitution = (a.restitution + b.restitution) / 2
    impulse = (1 + restitution) * speed / (light_a + light_b)
    if a.type == b.type:  # both can move: each goes half of the way
        depth *= 0.5
    for body, light, sign in ((a, light_a, -1.0), (b, light_b, 1.0)):
        if body.type == "dynamic":
            body.pos[0] += sign * nx * depth
            body.pos[1] += sign * ny * depth
            body.vel[0] += sign * nx * impulse * light
            body.vel[1] += sign * ny * impulse * light
    return True


def _collide(bodies, dt):
    """Let all bodies bounce that touch. Returns the pairs, for oncollision."""
    pairs = set()
    for i, a in enumerate(bodies):
        for b in bodies[i + 1 :]:
            if a.type == b.type == "static":
                continue
            contact = _contact(a, b, dt)
            if contact and _bounce(a, b, *contact):
                pairs.add(frozenset((a, b)))
    return pairs


# ---- window ----
def _open_window(width, height):
    pygame.display.init()
    pygame.font.init()
    pygame.display.set_caption("PhySim Simulation")
    font = pygame.font.Font(None, max(20, height // 25))
    return pygame.display.set_mode((width, height)), font


def _draw(screen, body):
    """Draw a body. In PhySim, y points upwards; on the screen, downwards."""
    x, y = body.pos[0], screen.get_height() - body.pos[1]
    is_circle = body.shape == "circle"
    size = body.radius if is_circle else max(body.width, body.height)
    if not (abs(x) < 1e5 and abs(y) < 1e5 and size < 1e5):
        return  # too large or too far away for pygame, or not a number
    if is_circle:
        pygame.draw.circle(screen, body.colour, (x, y), max(1, body.radius))
    else:
        width, height = max(1, body.width), max(1, body.height)
        corner = x - width / 2, y - height / 2
        pygame.draw.rect(screen, body.colour, (corner, (width, height)))


def _draw_trails(screen, bodies, length=250):
    """Draw the last steps of each moving body, darker where they are older."""
    moving = [body for body in bodies if body.type == "dynamic"]
    for body in moving:
        x, y = body.pos[0], screen.get_height() - body.pos[1]
        if abs(x) < 1e5 and abs(y) < 1e5:
            body.trail = body.trail[1 - length :] + [(x, y)]
    for i in range(1, length):  # the oldest first, so the newest lie on top
        for body in moving:
            if i < len(body.trail):
                light = 0.9 * i / len(body.trail)
                colour = [
                    b + (c - b) * light for b, c in zip(_background, body.colour)
                ]
                pygame.draw.line(screen, colour, body.trail[i - 1], body.trail[i], 3)


def _show(screen, font, bodies, time, trails):
    screen.fill(_background)
    if trails:
        _draw_trails(screen, bodies)
    for body in bodies:
        _draw(screen, body)
    label = font.render(f"Time: {time:.2f}", True, "white", _background)
    screen.blit(label, (12, 12))
    pygame.display.flip()


def _check_window():
    """Stop when the user closes the window."""
    if pygame.event.get(pygame.QUIT):
        pygame.quit()
        sys.exit()


_background = (24, 26, 34)
