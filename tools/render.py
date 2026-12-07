#!/usr/bin/env python3
"""Render an HLOGO primitive dump to a static PNG.

Usage: python3 tools/render.py dump.txt out.png [size] [zoom]

The dump format is one primitive per line (see app/Main.hs, the "dump"
subcommand): L x1 y1 x2 y2 r g b | P id x y heading | G id | U n | K.
Only lines matter for a still image; U (backtrack erasure) pops the most
recent live segments, everything else is ignored.

Prints the surviving segment count and the ink bounding box, so
composition can be tuned by numbers before looking at the picture.

The PNG is the canvas centered on the origin at 1 data unit per pixel:
size 800 (the default) reproduces the browser's ±400 raster exactly.
size must be even — an odd side shifts every edge half a pixel off the
integer grid. Ink outside the canvas is clipped, as the browser clips at
its own edges.

zoom (default 1) is an integer magnification: the output is size*zoom
pixels with strokes scaled to match — the same raster a hidpi browser
shows. Fractional px-per-unit ratios would antialias every stroke edge
against the background, so zoom stays an integer.
"""

import sys

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
from matplotlib.collections import LineCollection


def main():
    src, dst = sys.argv[1], sys.argv[2]
    # Square canvas side in data units (= px). Even, so the centered
    # canvas keeps integer coordinates on pixel boundaries.
    size = int(sys.argv[3]) if len(sys.argv) > 3 else 800
    zoom = int(sys.argv[4]) if len(sys.argv) > 4 else 1
    if size % 2:
        sys.exit(f"canvas size must be even, got {size}")
    if zoom < 1:
        sys.exit(f"zoom must be a positive integer, got {zoom}")
    half = size / 2

    live = []  # surviving segments, in draw order: ((x1, y1), (x2, y2), (r, g, b))
    total = 0
    undone = 0
    with open(src) as f:
        for line in f:
            parts = line.split()
            if not parts:
                continue
            if parts[0] == "L":
                x1, y1, x2, y2 = map(float, parts[1:5])
                rgb = tuple(int(parts[5 + i]) / 255 for i in range(3))
                live.append(((x1, y1), (x2, y2), rgb))
                total += 1
            elif parts[0] == "U":
                n = int(parts[1])
                del live[len(live) - n :]
                undone += n

    if not live:
        print(f"{src}: no ink")
        return

    xs = [p for seg in live for p in (seg[0][0], seg[1][0])]
    ys = [p for seg in live for p in (seg[0][1], seg[1][1])]
    print(
        f"{src}: {total} lines ({undone} undone, {len(live)} survive)\n"
        f"  bbox x [{min(xs):8.1f}, {max(xs):8.1f}]  y [{min(ys):8.1f}, {max(ys):8.1f}]"
        f"  (canvas ±{half:g})"
    )

    # Raster geometry mirrors the browser canvas (index.html): the canvas
    # at 1 data unit = 1 px, so the size-800 default is the same 800x800
    # raster the browser shows. Strokes that merely touch then share an
    # exact pixel boundary; at a fractional px-per-unit ratio each stroke
    # antialiases its edge against the background instead, leaving a faint
    # seam between them. Keep dpi a multiple of 100 so integer coordinates
    # stay on pixels.
    unit_pt = 72 / 100  # 100 data units per inch, at any dpi
    fig, ax = plt.subplots(figsize=(size / 100, size / 100), dpi=100 * zoom)
    ax.set_position([0, 0, 1, 1])
    # Stroke width in data units, matching the web renderer's lineWidth=2
    # (index.html): drawings whose look depends on strokes touching render
    # solid here too.
    ax.add_collection(
        LineCollection(
            [(seg[0], seg[1]) for seg in live],
            colors=[seg[2] for seg in live],
            linewidths=2 * unit_pt,
            capstyle="round",
        )
    )
    ax.set_xlim(-half, half)
    ax.set_ylim(-half, half)
    ax.set_aspect("equal")
    ax.axis("off")
    fig.savefig(dst, facecolor="white")
    plt.close(fig)
    print(f"  -> {dst} ({size * zoom}x{size * zoom} px)")


if __name__ == "__main__":
    main()
