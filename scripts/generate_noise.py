import os
import random
from PIL import Image

WIDTH = 256
HEIGHT = 256
FRAME_COUNT = 20

os.makedirs("noise_frames", exist_ok=True)

for frame in range(FRAME_COUNT):
    img = Image.new("L", (WIDTH, HEIGHT))
    pixels = img.load()
    for x in range(WIDTH):
        for y in range(HEIGHT):
            pixels[x, y] = random.randint(0, 255)
    img.save(f"noise_frames/frame_{frame:03d}.png")
