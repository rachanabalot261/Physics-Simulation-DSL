import pygame
import sys

pygame.init()
WIDTH, HEIGHT = 200, 300
screen = pygame.display.set_mode((WIDTH, HEIGHT))
pygame.display.set_caption("PhySim Simulation")
clock  = pygame.time.Clock()

BG_COLOUR      = (40,  40,  45)
DYNAMIC_COLOUR = (100, 180, 255)
STATIC_COLOUR  = (200, 200, 200)

# ---- bodies ----
# earth (dynamic)
earth = {
    "mass"   : 5.97e+24,
    "pos"    : [0, 0],
    "vel"    : [0, 0],
    "type"   : "dynamic",
    "radius" : 2,
}

# ---- forces ----
# force function 0
def force_0(earth, time):
    return ([time, time] if (time > 0) else [earth["pos"][0], earth["pos"][1]])

# ---- simulation loop ----
dt    = 0.01
steps = int(1000)
step  = 0

running = True
while running and step < steps:
    step += 1
    time  = step * dt

    for event in pygame.event.get():
        if event.type == pygame.QUIT:
            pygame.quit()
            sys.exit()

    # apply forces
    fx, fy = force_0(earth, time)
    if earth["mass"] > 0:
        earth["vel"][0] += (fx / earth["mass"]) * dt
        earth["vel"][1] += (fy / earth["mass"]) * dt

    # update positions
    earth["pos"][0] += earth["vel"][0] * dt
    earth["pos"][1] += earth["vel"][1] * dt

    # run block statements
    if (2 > 1):
        x = earth["mass"][0]

    # draw
    screen.fill(BG_COLOUR)
    pygame.draw.circle(screen, DYNAMIC_COLOUR, (int(earth["pos"][0]), HEIGHT - int(earth["pos"][1])), int(earth["radius"]))

    pygame.display.flip()
    clock.tick(60)

# keep window open when done
while True:
    for event in pygame.event.get():
        if event.type == pygame.QUIT:
            pygame.quit()
            sys.exit()
