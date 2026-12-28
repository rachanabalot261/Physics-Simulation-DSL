"""Turn a PhySim program into an animated GIF, without opening a window.

    python3 tools/make_gif.py examples/figure_eight.phys eight.gif --trails

Needs pygame and Pillow. Build the compiler first (dune build).

The pictures in the README were made with these options:

    figure_eight     --trails --integrator verlet --start 4 --seconds 6.3 --height 300
    solar_system     --trails --start 4 --speed 2 --seconds 7 --square 200 --height 400
    pinball_machine  --trails --seconds 8 --height 400
"""

import argparse
import contextlib
import io
import subprocess
import tempfile
from pathlib import Path

import headless
import pygame
from PIL import Image

COMPILER = Path(__file__).parent.parent / "_build" / "default" / "bin" / "main.exe"


def palette_of(names):
    """The colours of all bodies, each in 16 steps from the background on.

    A GIF has only 256 colours. Pillow would choose them by area, and a small
    ball could get the colour of a larger one."""
    colours = sorted({body.colour for body in names["_bodies"]} | {(255, 255, 255)})
    values = []
    for colour in colours[:16]:
        for k in range(16):
            for b, c in zip(names["_background"], colour):
                values.append(round(b + (c - b) * k / 15))
    image = Image.new("P", (1, 1))
    image.putpalette(values)
    return image


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("program")
    parser.add_argument("gif")
    parser.add_argument("--start", type=float, default=0.0, help="time of the first frame")
    parser.add_argument("--seconds", type=float, default=6.0, help="length of the GIF")
    parser.add_argument("--speed", type=float, default=1.0, help="2 is twice as fast")
    parser.add_argument("--height", type=int, default=400, help="height in pixels")
    parser.add_argument("--square", type=int, metavar="X", help="cut out a square from X")
    parser.add_argument("--trails", action="store_true")
    parser.add_argument("--integrator", default="euler")
    args = parser.parse_args()

    delay = 0.05  # seconds for one frame
    frames = []
    palette = None

    def after_step(_step, names):
        nonlocal palette
        palette = palette or palette_of(names)
        # take a frame as soon as the simulation has reached its time
        if names["time"] < args.start + len(frames) * delay * args.speed:
            return
        screen = pygame.display.get_surface()
        data = pygame.image.tobytes(screen, "RGB")
        image = Image.frombytes("RGB", screen.get_size(), data)
        if args.square is not None:
            image = image.crop((args.square, 0, args.square + image.height, image.height))
        width = round(image.width * args.height / image.height)
        frames.append(image.resize((width, args.height), Image.Resampling.LANCZOS))
        if len(frames) >= args.seconds / delay:
            raise headless.Stop

    with tempfile.TemporaryDirectory() as folder:
        python = f"{folder}/program.py"
        command = [COMPILER, "--no-run", "-o", python, "--integrator", args.integrator]
        if args.trails:
            command.append("--trails")
        subprocess.run([*command, args.program], check=True, stdout=subprocess.DEVNULL)
        with contextlib.redirect_stdout(io.StringIO()):
            headless.run(python, 1_000_000, after_step)

    frames = [f.quantize(palette=palette, dither=Image.Dither.NONE) for f in frames]
    frames[0].save(
        args.gif,
        save_all=True,
        append_images=frames[1:],
        duration=round(delay * 1000),
        loop=0,
        optimize=True,
    )
    size = Path(args.gif).stat().st_size / 1e6
    print(f"{args.gif}: {len(frames)} frames, {frames[0].width}x{args.height}, {size:.2f} MB")


if __name__ == "__main__":
    main()
