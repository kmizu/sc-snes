"""Generate two original, freely shareable SNES test cartridges. Python 3 + Pillow.
SPDX-License-Identifier: 0BSD
"""
import random
import struct
from pathlib import Path
from PIL import Image, ImageDraw

def postcard(night):
    rng = random.Random(12)
    im = Image.new("P", (256, 224))
    d = ImageDraw.Draw(im)
    for i, y in enumerate([0, 32, 52, 69, 81, 90, 97]):
        d.rectangle((0, y, 255, 139), i)
    if night:
        for _ in range(85):
            d.point((rng.randrange(256), rng.randrange(78)), 7)
    d.ellipse((141, 44, 187, 90), 7)
    if night:
        d.ellipse((133, 40, 172, 79), 1)
    for _ in range(30):
        x, y = rng.randrange(256), rng.randrange(55, 100)
        d.line((x, y, x + rng.randrange(7, 48), y), 5, rng.choice([1, 2]))
    for layer in range(3):
        y = 100 + 14 * layer
        for x in range(-40, 300, 29):
            h = rng.randint(9, 38)
            d.polygon([(x-48, y), (x, y-h), (x+48, y)], 8+layer)
            d.polygon([(x, y-h), (x+48, y), (x+14, y)], 9+layer)
        d.rectangle((0, y, 255, 139), 8+layer)
    im.paste(im.crop((0, 44, 256, 134)).transpose(Image.Transpose.FLIP_TOP_BOTTOM), (0, 134))
    for y in range(134, 224):
        for _ in range(9):
            x = rng.randrange(256)
            d.line((x, y, x+rng.randrange(2, 19), y), rng.choice([8, 9, 10]))
        x = 164 + rng.randint(-17, 17)
        d.line((x, y, x+rng.randrange(3, 20), y), rng.choice([5, 6, 7]))
    # Lighthouse and rocky headland
    d.polygon([(0, 110), (58, 115), (91, 144), (0, 158)], 12)
    d.polygon([(43, 119), (48, 74), (58, 74), (63, 119)], 14)
    d.polygon([(54, 74), (58, 74), (63, 119), (55, 119)], 8)
    for y in (83, 102):
        d.rectangle((46 if y == 83 else 45, y, 60 if y == 83 else 61, y+6), 13)
    d.rectangle((46, 62, 60, 74), 12)
    d.rectangle((48, 64, 58, 71), 7)
    d.polygon([(42, 62), (53, 52), (64, 62)], 13)
    d.rectangle((42, 73, 64, 75), 12)
    for x in [*range(0, 40, 4), *range(206, 261, 5)]:
        y = 122 if x < 40 else 248 - (x-200)
        h = rng.randint(24, 75)
        d.line((x, y-h, x, y), 15, 2)
        for k in range(4, h, 4):
            d.polygon([(x, y-h+k-6), (x-k//5, y-h+k), (x+k//5, y-h+k)], 15)
    return im

def cartridge(im, colors):
    rom = bytearray(32768)
    code = bytearray()
    def write(reg, val):
        code.extend([0xa9, val & 255, 0x8d, reg & 255, reg >> 8])
    def dma(mode, dest, src, size):
        for i, v in enumerate([mode, dest, src, src >> 8, 0, size, size >> 8]):
            write(0x4300+i, v)
        write(0x420b, 1)
    write(0x2100, 128)
    write(0x2121, 0)
    dma(0, 0x22, 0x8200, 32)
    write(0x2115, 128)
    write(0x2116, 0)
    write(0x2117, 0)
    dma(1, 0x18, 0x8400, 0x7800)
    write(0x2105, 1)
    write(0x2107, 0x38)
    write(0x210b, 0)
    write(0x212c, 1)
    write(0x2100, 15)
    code.extend([0x80, 0xfe])
    rom[:len(code)] = code
    def word(pos, value):
        struct.pack_into("<H", rom, pos, value)
    for i, color in enumerate(colors.split()):
        word(512+i*2, sum((int(color[j:j+2], 16) >> 3) << (5*j//2) for j in (0, 2, 4)))
    for tile in range(896):
        word(0x7400+tile*2, tile)
        for row in range(8):
            pixels = [im.getpixel((tile%32*8+x, tile//32*8+row)) for x in range(8)]
            for bit in range(4):
                rom[1024+32*tile+16*(bit//2)+row*2+bit%2] = sum(
                    ((p >> bit) & 1) << (7-x) for x, p in enumerate(pixels))
    rom[0x7fc0:0x7fd5] = b"SC-SNES LIGHTHOUSE".ljust(21)
    rom[0x7fd5:0x7fdc] = bytes([32, 0, 5, 0, 1, 0, 0])
    word(0x7ffc, 0x8000)
    checksum = (sum(rom)+510) & 65535
    word(0x7fdc, checksum ^ 65535)
    word(0x7fde, checksum)
    return rom

for name, palette in [
    ("sunset", "494481 775095 b76091 e97785 ff9976 ffb080 ffce91 fff4b1 b87292 805788 54467b 3b3865 252448 e74949 ffe4b9 131730"),
    ("night", "0a163d 122457 193875 215294 3077a8 48a6bf 83d5cd fff5bb 43659a 29477b 182d58 14214a 0d1736 af4159 b8dded 070d24"),
]:
    Path(name+".sfc").write_bytes(cartridge(postcard(name == "night"), palette))
