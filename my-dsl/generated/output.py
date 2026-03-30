import pygame
import sys

pygame.init()
WIDTH, HEIGHT = 800, 600
screen = pygame.display.set_mode((WIDTH, HEIGHT))
pygame.display.set_caption("PhySim Simulation")
clock  = pygame.time.Clock()

BG_COLOUR      = (40,  40,  45)
DYNAMIC_COLOUR = (100, 180, 255)
STATIC_COLOUR  = (200, 200, 200)

# ---- collision helpers ----
def dot(a, b): return a[0]*b[0] + a[1]*b[1]
def sub(a, b): return [a[0]-b[0], a[1]-b[1]]
def length(v): return (v[0]**2 + v[1]**2) ** 0.5
def normalize(v):
    l = length(v)
    return [0,0] if l == 0 else [v[0]/l, v[1]/l]

def resolve_collision(b1, b2, normal):
    v1 = b1["vel"]
    v2 = b2["vel"]
    rv = [v1[0]-v2[0], v1[1]-v2[1]]
    vel_along_normal = dot(rv, normal)
    if vel_along_normal > 0:
        return
    inv_m1 = 0 if b1["type"] == "static" else 1 / b1["mass"]
    inv_m2 = 0 if b2["type"] == "static" else 1 / b2["mass"]
    j = -vel_along_normal / (inv_m1 + inv_m2)
    impulse = [j * normal[0], j * normal[1]]
    if b1["type"] == "dynamic":
        b1["vel"][0] += impulse[0] * inv_m1
        b1["vel"][1] += impulse[1] * inv_m1
    if b2["type"] == "dynamic":
        b2["vel"][0] -= impulse[0] * inv_m2
        b2["vel"][1] -= impulse[1] * inv_m2

# ---- bodies ----
# ball1 (dynamic)
ball1 = {
    "mass"   : 1,
    "pos"    : [100, 100],
    "vel"    : [80, 0],
    "type"   : "dynamic",
    "shape" : "circle",
    "radius" : 20,
}

# ball2 (dynamic)
ball2 = {
    "mass"   : 1,
    "pos"    : [700, 100],
    "vel"    : [(-80), 0],
    "type"   : "dynamic",
    "shape" : "circle",
    "radius" : 30,
}

# ---- forces ----
# ---- simulation loop ----
dt    = 0.01
steps = int(10000)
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

    # update positions
    ball1["pos"][0] += ball1["vel"][0] * dt
    ball1["pos"][1] += ball1["vel"][1] * dt
    ball2["pos"][0] += ball2["vel"][0] * dt
    ball2["pos"][1] += ball2["vel"][1] * dt
    # collisions
    bodies = [ball1, ball2]
    for i in range(len(bodies)):
        for j in range(i+1, len(bodies)):
            b1 = bodies[i]
            b2 = bodies[j]
            if b1["shape"] == "circle" and b2["shape"] == "circle":
                dx = b2["pos"][0] - b1["pos"][0]
                dy = b2["pos"][1] - b1["pos"][1]
                dist = (dx*dx + dy*dy) ** 0.5
                if dist < b1["radius"] + b2["radius"]:
                    normal = normalize([dx, dy])
                    resolve_collision(b1, b2, normal)
            elif b1["shape"] == "rectangle" and b2["shape"] == "rectangle":
                dx = b2["pos"][0] - b1["pos"][0]
                dy = b2["pos"][1] - b1["pos"][1]
                overlap_x = (b1["width"]/2 + b2["width"]/2) - abs(dx)
                overlap_y = (b1["height"]/2 + b2["height"]/2) - abs(dy)
                if overlap_x > 0 and overlap_y > 0:
                    if overlap_x < overlap_y:
                        normal = [1,0] if dx > 0 else [-1,0]
                    else:
                        normal = [0,1] if dy > 0 else [0,-1]
                    resolve_collision(b1, b2, normal)
            else:
                if b1["shape"] == "rectangle":
                    b1, b2 = b2, b1
                if b1["shape"] == "circle" and b2["shape"] == "rectangle":
                    cx, cy = b1["pos"]
                    rx, ry = b2["pos"]
                    hw = b2["width"] / 2
                    hh = b2["height"] / 2
                    closest_x = max(rx - hw, min(cx, rx + hw))
                    closest_y = max(ry - hh, min(cy, ry + hh))
                    dx = cx - closest_x
                    dy = cy - closest_y
                    if dx*dx + dy*dy < b1["radius"]**2:
                        normal = normalize([dx, dy])
                        resolve_collision(b1, b2, normal)

    # draw
    screen.fill(BG_COLOUR)
    if ball1["shape"] == "circle":
        pygame.draw.circle(screen, DYNAMIC_COLOUR, (int(ball1["pos"][0]), HEIGHT - int(ball1["pos"][1])), int(ball1["radius"]))
    elif ball1["shape"] == "rectangle":
        rect = pygame.Rect(int(ball1["pos"][0] - ball1["width"] / 2), HEIGHT - int(ball1["pos"][1] + ball1["height"] / 2), int(ball1["width"]), int(ball1["height"]))
        pygame.draw.rect(screen, DYNAMIC_COLOUR, rect)
    if ball2["shape"] == "circle":
        pygame.draw.circle(screen, DYNAMIC_COLOUR, (int(ball2["pos"][0]), HEIGHT - int(ball2["pos"][1])), int(ball2["radius"]))
    elif ball2["shape"] == "rectangle":
        rect = pygame.Rect(int(ball2["pos"][0] - ball2["width"] / 2), HEIGHT - int(ball2["pos"][1] + ball2["height"] / 2), int(ball2["width"]), int(ball2["height"]))
        pygame.draw.rect(screen, DYNAMIC_COLOUR, rect)

    pygame.display.flip()
    clock.tick(int(1/dt))

# keep window open when done
while True:
    for event in pygame.event.get():
        if event.type == pygame.QUIT:
            pygame.quit()
            sys.exit()
