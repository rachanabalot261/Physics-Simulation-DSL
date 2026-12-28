"""Run a program written by the PhySim compiler without a window.

    python3 tools/headless.py generated/output.py 300

runs 300 steps as fast as possible. The other tools import run().
"""

import os
import sys

os.environ["SDL_VIDEODRIVER"] = "dummy"
os.environ["PYGAME_HIDE_SUPPORT_PROMPT"] = "1"

import pygame  # noqa: E402  (must come after the two lines above)


class Stop(BaseException):
    """Raised inside the program to end it."""


def run(path, steps, after_step=lambda step, names: None):
    """Run the program at most that many steps; return how many it has done.

    after_step gets the number of the step and all global names of the program.
    """
    names = {"__name__": "__main__"}
    done = 0

    def flip():  # the program calls this once in each step
        nonlocal done
        done += 1
        after_step(done, names)
        if done >= steps:
            raise Stop

    class Clock:
        ticks = 0

        def tick(self, _rate):  # does not wait
            self.ticks += 1
            if self.ticks > done:  # the last step is over
                raise Stop

    pygame.display.flip = flip
    pygame.time.Clock = Clock
    with open(path, encoding="utf-8") as file:
        code = compile(file.read(), path, "exec")
    try:
        exec(code, names)
    except Stop:
        pass
    return done


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    print("steps done:", run(sys.argv[1], int(sys.argv[2])), file=sys.stderr)
