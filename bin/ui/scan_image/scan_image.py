#!/usr/bin/env python3
# gui: Image Scanner: turn photos of hand-drawn notes into clean scans, and crop and edit them
"""Image Scanner: turn photographed hand-drawn images into clean scans.

Removes the paper background, uneven lighting and dot grid from a photo of a
pen drawing, leaving the ink, in its own colours, on a white (or, with
--background transparent, a transparent) background. Stroke edges stay smooth
(alpha follows the ink darkness). The
result can then be rotated and cropped, including a perspective crop: any
four corners in the photo become the corners of the output rectangle.

Usage:

    gui scan_image                     # web GUI for the images in the current directory
    gui scan_image figures/            # ... in figures/
    gui scan_image figures/sketch.jpg  # ... in figures/, starting on sketch.jpg
                                   # (the page can change to another directory)
    gui scan_image a.jpg notes/        # several files and directories at once
    gui scan_image --local figures/    # served by this command, until Ctrl+C
    gui scan_image --batch euler-rotation-y.png \
        --erase 720,810,760,841 --crop 100,50,1900,1400
    gui scan_image --batch sketch \
        --erase-lasso 10,10,60,12,30,50 --crop-quad 100,50,1900,80,1880,1400,90,1390
    gui scan_image --batch sketch --keep-area 80,300,900,300,900,700,80,700
    gui scan_image --batch sketch --pen-stroke 6,d03b3b,300,400,900,420
    gui scan_image --batch sketch --move-area 1,0,250,0,1,-40,100,100,400,100,400,300,100,300

The GUI is the page at http://scan_image.localhost, which is there at any
time (see ../serve.py): the command has it show the images and opens it. It
goes on showing them, also when it is opened by its address later. Where
that address is not set up, or with --local, the command serves the page
itself.

A directory lists its PNG, JPEG and WebP images (not those in subdirectories);
a file lists the images in its directory, and images that appear there while
the GUI runs are added to its list. With --batch, the .png extension of a file
is optional.

The web GUI shows the original and cleaned images side by side and updates
the cleaned one as you change the settings. In Highlight mode, paint over
the parts that do not come out well, such as those with specks, with a thick
brush, on either image. Each highlighted part (the strokes that touch) then
gets a floor, core and min_area of its own, which take the specks out there
and show the ink best (see optimize_settings), and which blend into the rest
of the image around its edge. The rest keeps the settings of the panel, and
nothing is cut away. A subtractive highlight is for a part that has nothing
to show, only specks: its settings are those with which nothing shows there
(see clear_settings). How far a highlight fades out around its edge is its
feather. The Erase tool's eraser, set to Strokes, reshapes highlights and
pen strokes,
and a click on a brush stroke selects it, to delete it. In Keep mode, draw
around the parts to keep, with a rectangle, an ellipse or a lasso: with any
such area, everything outside them is left out. In
Erase mode, draw around stray marks to blank them out, on the original or on
the cleaned image, with a rectangle, an ellipse or a lasso. In Move mode,
draw around a part of the drawing the same way, on either image, then drag it
elsewhere, scale it by its handles or turn it; pen strokes inside it go
along. Ctrl+C copies the selected area and Ctrl+V puts the copy down under
the mouse, selected, to move it on from there. A highlight stroke, an erase
area or a keep area has the same frame once it is clicked, with the Move
tool or its own, to move, scale and turn it. With the Pan tool, a drag moves
the view and a click selects what is there, with its tool. In Pen mode, draw on either image, in a
colour of the palette (which the browser remembers in a cookie, with the colours you change in it,
the pen's size and the other tools' options: they are the same for every image). The pen can have a
feather too, which softens the edge of its strokes. The eraser (one of the Erase tool's shapes) is a
hard brush: set to Pixels, what it goes over is an erase area; set to Strokes, it takes away from
the pen strokes and from the highlights. With the Select tool, a click selects whatever is there,
and a rectangle or a lasso all that is in it: one thing has the Move tool's frame, several are moved
or deleted together. Each tool's options show in the top line while it is in use. In Crop mode, draw
the crop box, then drag its corners (perspective: the four corners become those of the output
rectangle), edges or inside, on the original. A drag from just outside a corner of the crop box
turns it there (Shift: in steps of 5 degrees), with the angle shown by the mouse: the photo stays as
it is, and the edited image shows what is in the box, upright. The image itself is turned by a drag
from just outside a corner of the photo on the original, or of the edited image, with any tool, by a
slider, and by 90 degrees: it then turns on the original too, under the crop box. "Crop to ink" sets
the crop box around all remaining ink, with a margin. Each setting has a slider and can be typed in.
Below the min-area slider, a histogram shows the sizes of the solid ink blobs in the crop box, up to
the 95th percentile (larger blobs are always kept); drag on it to set the range the slider covers.
"Save" writes the result (commits it); "Save As" writes it as another version of the image, under a
name of its own, which is cleaned from a copy of the same photo and edited on its own from then on;
"Delete" moves the image, with its original and saved settings, to the trash. An image that is added
to others when it is deleted still shows in them: its photo and settings are kept for them (in
.edit_image_originals/deleted/), and it only cannot be opened any more.

Erase and crop boxes are x0,y0,x1,y1 in pixels of the original photo, so they
stay the same when an image is processed again from its original. Erase
lassos are x,y points and a crop quad is the x,y photo positions of the
output's top-left, top-right, bottom-right and bottom-left corners, also in
photo pixels (0,0 is the top-left corner of the top-left pixel). A keep area
is x,y points too. A pen stroke is its width, its colour and the x,y points
of its centre line, in photo pixels. A moved area is the x,y points
around it and the matrix a,b,c,d,e,f that takes each photo point x,y of it to
where it goes: a x + b y + c, d x + e y + f.

Committing (or --batch) moves the original photo into a hidden
.edit_image_originals/ directory next to it and puts the cleaned image in its
place, so documents that include it need no change. The cleaned image is
always PNG (which can be transparent), so sketch.jpg becomes sketch.png; on a
white background it has no alpha channel. If an
original already exists there, the image is re-cleaned from that original
and the original is left as is. The settings, erase boxes and crop box used
are saved next to the original (.edit_image_originals/<name>.json), and the
GUI starts from them when the image is opened again, so editing can go on
where it left off. See "Saved settings" below for the rules that keep these
files readable across versions of this script.

How it works:
  1. Flatten uneven lighting by dividing each colour channel by an estimate
     of the paper (which looks past ink areas up to paper_px wide). A
     pixel's darkness is that of its darkest channel.
  2. Find solid ink (clearly darker than any grid dot) and drop specks too
     small to be pen strokes.
  3. Keep pixels within a few pixels of that ink (its soft edges). Grid dots,
     even ones touching a stroke, are mostly farther away and get dropped.
  4. With fill_px, find coloured-in areas (shading too wide to be a stroke
     or dot) and make them opaque, together with the unshaded gaps up to
     fill_px wide between them and the lines around them.
  5. Blank out everything outside the keep areas if there are any, and the
     erase boxes and lassos. Then move the moved areas, one after the
     other: the ink in each is taken out (or, for a copy, left) and put down,
     resampled, where its matrix takes it, over what is there (see
     move_areas). Then crop (a crop
     quad is resampled into its output rectangle).
  6. Colour the ink by unmixing each pixel into paper and ink. Black ink
     stays black, also where the photo gives it a tint (setting black: in
     warm light, black ink comes out brown; the tint of the main ink is
     measured and taken out). Filled areas get a smoothed version of their
     shading's colour, without its texture or the grid dots.
  7. With a white background, blend the ink over white.
  8. Draw the pen strokes over the result.

The steps work on strips of the photo in parallel, and the GUI's server keeps
each step's result for the settings it was made with, makes only the part of
the cleaned image that shows in the browser, and no finer than the screen
(see Photo). What is committed is always the whole image at full size.

Requires numpy, scipy and Pillow.
"""

import argparse
import concurrent.futures
import datetime
import glob
import hashlib
import io
import json
import math
import os
import re
import shutil
import subprocess
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler
from pathlib import Path
from urllib.parse import unquote, urlparse

import numpy as np
from PIL import Image, ImageDraw, ImageFilter, ImageOps
from scipy import ndimage as ndi

sys.path.insert(
    0, str(Path(__file__).resolve().parent.parent)
)  # for serve.py, which the tools share

import serve

# The GUI's page: bin/ui/scan_image/static/, in the theme shared by the
# dotfiles' pages, bin/ui/theme.css, with what they do alike, bin/ui/ui.js.
UI_DIR = Path(__file__).resolve().parent.parent
# The directories that the page at http://scan_image.localhost showed last, for its server to
# show again when it is started the next time (it stops while the page is not used, see
# ../serve.py): {"dirs": [...]}.
SHOWN_FILE = Path.home() / ".local" / "state" / "scan_image" / "shown.json"
GUI_FILES = {
    "/": ("scan_image/static/index.html", "text/html; charset=utf-8"),
    "/index.html": ("scan_image/static/index.html", "text/html; charset=utf-8"),
    "/app.js": ("scan_image/static/app.js", "text/javascript; charset=utf-8"),
    "/style.css": ("scan_image/static/style.css", "text/css; charset=utf-8"),
    "/theme.css": ("theme.css", "text/css; charset=utf-8"),
    "/ui.js": ("ui.js", "text/javascript; charset=utf-8"),
}
# Directory, next to the edited images, that keeps their originals and the
# settings they were committed with.
ORIGINALS_DIR = ".edit_image_originals"
# In it: the originals (and saved settings) of images that were deleted while
# they were added to others, which go on showing them (see keep_for_others).
DELETED_DIR = "deleted"
IMAGE_TYPES = {
    ".png": "image/png",
    ".jpg": "image/jpeg",
    ".jpeg": "image/jpeg",
    ".webp": "image/webp",
}
IMAGE_SUFFIXES = set(IMAGE_TYPES)

# Processing settings, with defaults and the ranges offered in the GUI (or,
# for a setting with `choices`, the values it can take).
# A setting added later may also need `saved_default`: the value that
# reproduces the old behaviour, used for saved settings written before the
# setting existed (see "Saved settings").
SETTINGS = {
    "paper_px": dict(
        default=400,
        saved_default=72,
        min=8,
        max=2000,
        step=8,
        type=int,
        help="widest ink area, in pixels, that the paper and lighting "
        "estimate sees past; wider shading comes out washed out",
    ),
    "core": dict(
        default=0.4,
        saved_default=0.55,
        min=0.2,
        max=0.95,
        step=0.01,
        type=float,
        help="darkness (0-1) of solid ink; grid dots must stay below it",
    ),
    "floor": dict(
        default=0.12,
        min=0.0,
        max=0.5,
        step=0.01,
        type=float,
        help="darkness that becomes fully transparent",
    ),
    "edge_px": dict(
        default=1,
        saved_default=3,
        min=0,
        max=10,
        step=1,
        type=int,
        help="width in pixels of soft stroke edges kept around solid ink",
    ),
    # The GUI can widen this slider's range past `max` (up to the largest
    # blob), so only `min` is enforced.
    "min_area": dict(
        default=1,
        saved_default=120,
        min=1,
        max=2000,
        step=1,
        type=int,
        open_max=True,
        help="smallest ink blob kept, in pixels; smaller ones are noise",
    ),
    "fill_px": dict(
        default=0,
        saved_default=0,
        min=0,
        max=200,
        step=1,
        type=int,
        help="fill coloured-in areas solid, in one smooth colour, closing "
        "unshaded gaps up to this wide (pixels) between the shading "
        "and the lines around it; 0 = off",
    ),
    "saturation": dict(
        default=1.0,
        min=0.0,
        max=3.0,
        step=0.05,
        type=float,
        help="ink colour saturation: 0 = grey, 1 = as photographed",
    ),
    "black": dict(
        default=1.0,
        saved_default=0.0,
        min=0.0,
        max=1.0,
        step=0.05,
        type=float,
        help="how far the tint of the main (darkest) ink is taken out, so "
        "that black ink is black also in warm light; other inks keep "
        "their colour; 0 = off",
    ),
    "background": dict(
        default="white",
        saved_default="transparent",
        choices=("white", "transparent"),
        type=str,
        help="background of the cleaned image: white (opaque, with the "
        "ink blended over it), or transparent",
    ),
}
DEFAULTS = {k: s["default"] for k, s in SETTINGS.items()}


# Image processing ------------------------------------------------------------

# Threads for the steps that work on each part of a photo by itself (numpy,
# scipy and Pillow all let other threads run meanwhile).
POOL = concurrent.futures.ThreadPoolExecutor(max(1, min(os.cpu_count() or 1, 16)))


def by_rows(f, rows, margin=0):
    """f(slice) for all `rows` image rows, worked out in strips in parallel.

    `f` gets a slice of rows and returns an array with one entry per row of
    it. A filter that looks `margin` rows up and down gets strips that much
    larger, so that the result is the same as for the whole image at once.
    Not for use inside a POOL task.
    """
    n = max(1, min(POOL._max_workers, rows // 128))
    edges = np.linspace(0, rows, n + 1).astype(int)

    def strip(i):
        a, b = int(edges[i]), int(edges[i + 1])
        lo, hi = max(a - margin, 0), min(b + margin, rows)
        return f(slice(lo, hi))[a - lo : b - lo]

    parts = list(POOL.map(strip, range(n)))
    return parts[0] if n == 1 else np.concatenate(parts)


def flatten(src, paper_px=SETTINGS["paper_px"]["default"]):
    """The photo at `src` as RGB (0-1) relative to the paper: paper is white.

    Ink areas up to about `paper_px` pixels wide are seen past when
    estimating the paper; wider ones count as (darker) paper.
    """
    rgb = np.asarray(Image.open(src).convert("RGB"))
    flat = np.empty(rgb.shape, np.float32)

    def one(ch):
        # Estimate the paper colour at low resolution, per channel (this also
        # white-balances): a grey closing removes the dark ink, and blurring
        # smooths what is left.
        channel = rgb[..., ch].astype(np.float32) / 255
        small = ndi.zoom(channel, 0.125, order=1)
        size = max(int(round(paper_px / 8)), 1)
        paper = ndi.gaussian_filter(ndi.grey_closing(small, size=size), 3)
        paper = ndi.zoom(paper, np.array(channel.shape) / np.array(paper.shape), order=1)
        paper = paper[: channel.shape[0], : channel.shape[1]]
        flat[..., ch] = np.clip(channel / np.maximum(paper, 1e-3), 0, 1)

    list(POOL.map(one, range(3)))
    return flat


def darkness(flat):
    """Ink darkness: 0 for paper, 1 for black.

    Coloured ink counts by its darkest channel, so red ink is as dark as it
    looks in the green and blue channels. For grey photos this is plain
    darkness.
    """
    return 1 - np.minimum(np.minimum(flat[..., 0], flat[..., 1]), flat[..., 2])


def ink_balance(flat, dark, ink):
    """How much lighter than its darkest channel the main ink in mask `ink`
    is in each channel (three shares, the darkest channel's 1), or None if
    there is too little ink to tell.

    Black ink should be as dark in every channel, but in a photo it often is
    not: in warm light it keeps some red and loses all blue, and comes out
    brown. The main ink is the darkest quarter of the ink (over all channels:
    coloured ink is light in one of them), and its darkness per channel,
    relative to its darkest, is what ink_hue divides out again: the
    counterpart for the ink of the white balance that flatten does for the
    paper. It is the darkness of the most tinted of the main ink (the lowest
    tenth, per channel), so that the soft edges of strokes, which are more
    tinted than their middle, come out black too: taking out too much cannot
    tint black ink the other way, as no channel gets darker than the darkest.
    """
    depth, most = 1 - flat[ink], dark[ink]
    if len(most) < 50:
        return None
    overall = depth.mean(axis=1)
    main = overall >= np.percentile(overall, 75)
    shares = np.percentile(depth[main] / np.maximum(most[main], 1e-6)[:, None], 10, axis=0)
    # (To 0.01: steady while other settings change a little.)
    return tuple(round(float(max(v, 0.3)), 2) for v in shares / max(shares.max(), 1e-6))


def ink_hue(flat, dark, sigma=1.5, balance=None):
    """RGB colour (0-1) of the ink at each pixel, as photographed.

    Each pixel is paper mixed with ink in proportion `dark`, so per channel
    flat = (1 - dark) + dark * ink. Solving for dark * ink and averaging over
    a small neighbourhood (weighted by darkness) gives faint stroke edges the
    colour of the stroke. Black or grey ink comes out black; with `balance`
    (see ink_balance), so does ink with the tint of the main ink.
    """

    def part(rows):
        f, d = flat[rows], dark[rows]
        if balance is None:
            covered = np.clip(f - 1 + d[..., None], 0, None)  # dark * ink
        else:  # each channel as dark as it would be without the tint
            covered = np.clip(d[..., None] - (1 - f) / np.array(balance, np.float32), 0, None)
        den = np.maximum(ndi.gaussian_filter(d * d, sigma), 1e-6)
        ink = np.empty_like(f)
        for ch in range(3):
            ink[..., ch] = ndi.gaussian_filter(covered[..., ch] * d, sigma) / den
        return ink

    return by_rows(part, dark.shape[0], margin=int(4 * sigma + 0.5) + 2)


def saturated(ink, saturation=1.0):
    """Ink colour `ink` (see ink_hue) at `saturation`: 0 = grey, 1 = as is."""

    def part(rows):
        gray = (ink[rows] @ np.array([0.299, 0.587, 0.114], np.float32))[..., None]
        return np.clip(gray + saturation * (ink[rows] - gray), 0, 1)

    return by_rows(part, ink.shape[0])


def ink_color(flat, dark, saturation=1.0):
    """RGB colour (0-1) of the ink at each pixel (see ink_hue, saturated)."""
    return saturated(ink_hue(flat, dark), saturation)


# Shading narrower than this (in pixels) counts as lines or dots, not as an
# area to fill (grid dots are about 8 pixels across).
SHADE_MIN_WIDTH = 11
# Filled areas take their colour from shading at least this far (in pixels)
# from black lines.
LINE_COLOR_PX = 5


def disk(radius):
    """Boolean disk structuring element of `radius` pixels."""
    y, x = np.ogrid[-radius : radius + 1, -radius : radius + 1]
    return x * x + y * y <= radius * radius


def shade_fill(flat, dark, core, floor, fill_px, min_area):
    """Coloured-in areas of flattened photo `flat`, as boolean masks
    `shaded`, `lines` and `filled` (see fill_source and colored for how
    they are coloured).

    Shading is ink darker than `level`, halfway from `floor` to `core`, in
    areas at least SHADE_MIN_WIDTH wide (so not grid dots or coloured
    strokes). Lines are ink darker than `level` in every channel (black ink
    and its grey edges); they are not shading. A gap is light paper that a
    closing of all the ink (shading and lines) with a disk `fill_px` wide
    fills in, so it is narrower than `fill_px` between ink on both sides.
    `filled` is the shading, the gaps that touch it, and holes in these
    smaller than `min_area` pixels (grid dots, specks). Paper enclosed by
    lines alone, such as an outlined highlight, stays as is.
    """
    level = (floor + core) / 2
    lightest = np.maximum(np.maximum(flat[..., 0], flat[..., 1]), flat[..., 2])
    lines = lightest < 1 - level
    shaded = ndi.binary_opening((dark > level) & ~lines, disk(SHADE_MIN_WIDTH // 2))
    ink = shaded | lines
    # Closing (dilation, then erosion) by distance transforms, fast for any
    # width, at half resolution (gaps are cut back to the ink exactly below).
    h, w = ink.shape
    pad = np.pad(ink, [(0, h % 2), (0, w % 2)])
    half = pad[0::2, 0::2] | pad[1::2, 0::2] | pad[0::2, 1::2] | pad[1::2, 1::2]
    r = fill_px / 4
    far = ndi.distance_transform_edt(~half) > r
    closed = ndi.distance_transform_edt(~far) > r
    gaps = closed.repeat(2, axis=0).repeat(2, axis=1)[:h, :w] & ~ink
    # 4-connected, so that gaps do not leak diagonally through thin lines.
    labels, n = ndi.label(gaps)
    keep = np.zeros(n + 1, bool)
    keep[np.unique(labels[ndi.binary_dilation(shaded)])] = True
    keep[0] = False
    filled = shaded | keep[labels]
    labels, _ = ndi.label(~filled)
    small = np.bincount(labels.ravel()) < min_area
    small[0] = False
    return shaded, lines, filled | small[labels]


def fill_source(shaded, lines):
    """The shaded pixels that filled areas take their colour from: those at
    least LINE_COLOR_PX from any line, away from the lines' dark edges (and
    their colour, which ink_color spreads a little)."""
    return shaded & ~ndi.binary_dilation(lines, disk(LINE_COLOR_PX))


def fill_color(color, source, cell=4, median=5):
    """Smooth colour field for filled areas: the colour `color` of the
    `source` pixels, averaged over `cell` x `cell` pixel cells, spread
    smoothly into cells without enough of them, median filtered over
    `median` x `median` cells (removing grid dots and texture) and scaled
    back up."""
    h, w = source.shape
    H, W = -(-h // cell) * cell, -(-w // cell) * cell
    weight = np.pad(source.astype(np.float32), [(0, H - h), (0, W - w)])
    sums = np.pad(color * source[..., None], [(0, H - h), (0, W - w), (0, 0)])
    weight = weight.reshape(H // cell, cell, W // cell, cell).sum(axis=(1, 3))
    sums = sums.reshape(H // cell, cell, W // cell, cell, 3).sum(axis=(1, 3))
    have = weight >= cell * cell / 4
    if not have.any():
        return color
    small = np.where(have[..., None], sums / np.maximum(weight, 1e-6)[..., None], 0)
    # Fill the other cells with a weighted average of the cells around them,
    # over wider and wider neighbourhoods until there is enough to go on;
    # the rest takes the colour of the nearest cell.
    base, todo = small.copy(), ~have
    for sigma in (2, 6, 18):
        if not todo.any():
            break
        den = ndi.gaussian_filter(have.astype(np.float32), sigma)
        ok = todo & (den > 0.05)
        for ch in range(3):
            num = ndi.gaussian_filter(base[..., ch], sigma)
            small[..., ch][ok] = num[ok] / den[ok]
        todo &= ~ok
    if todo.any():
        idx = ndi.distance_transform_edt(~have, return_distances=False, return_indices=True)
        small[todo] = small[tuple(i[todo] for i in idx)]
    out = np.empty((H, W, 3), np.float32)
    for ch in range(3):
        c = ndi.median_filter(small[..., ch], size=median)
        out[..., ch] = ndi.zoom(c, cell, order=1, grid_mode=True, mode="nearest")
    return np.clip(out[:h, :w], 0, 1)


def ink_blobs(dark, core):
    """Solid ink blobs: a label image (0 = no ink) and each blob's area in
    pixels (blob i has area areas[i - 1])."""
    labels, _ = ndi.label(dark > core, structure=np.ones((3, 3)))
    return labels, np.bincount(labels.ravel())[1:]


def polygon_mask(shape, points):
    """Boolean mask of an image of `shape` (rows, cols) that is True inside
    the polygon through x,y `points`."""
    mask = Image.new("1", (shape[1], shape[0]), 0)
    ImageDraw.Draw(mask).polygon([tuple(map(float, p)) for p in points], fill=1, outline=1)
    return np.asarray(mask)


def keep_mask(shape, strokes, areas=()):
    """The part of an image of `shape` (rows, cols) that is under brush
    strokes or inside areas, as a 0-1 array (soft at the very edge of a
    stroke), or None if there are neither.

    `strokes` are brush strokes, in the order they were made: each a dict
    with the brush `width` and the `points` of its centre line (x,y in photo
    pixels), with round ends. A stroke with `erase` set is one of the eraser
    instead: it takes away from the strokes before it. `areas` are polygons
    of x,y points, which add to the strokes.
    """
    painted = any(not s.get("erase") for s in strokes)
    if not painted and not areas:
        return None
    mask = Image.new("L", (shape[1], shape[0]), 0)
    if painted:
        draw = ImageDraw.Draw(mask)
        for s in strokes:
            fill, r = 0 if s.get("erase") else 255, s["width"] / 2
            pts = [tuple(p) for p in s["points"]]
            if len(pts) > 1:
                draw.line(pts, fill=fill, width=max(int(round(2 * r)), 1), joint="curve")
            for x, y in (pts[0], pts[-1]):
                draw.ellipse((x - r, y - r, x + r, y + r), fill=fill)
        mask = mask.filter(ImageFilter.BoxBlur(1))
    mask = np.asarray(mask, np.float32) / 255
    for points in areas:
        mask[polygon_mask(shape, points)] = 1
    return mask


def clamp_crop(crop, shape):
    """Crop box clipped to an image of `shape` (rows, cols), or None."""
    if crop is None:
        return None
    h, w = shape
    x0, y0, x1, y1 = crop
    x0, x1 = sorted((min(max(x0, 0), w), min(max(x1, 0), w)))
    y0, y1 = sorted((min(max(y0, 0), h), min(max(y1, 0), h)))
    if x1 - x0 < 1 or y1 - y0 < 1:
        raise ValueError(f"crop box {tuple(crop)} is empty in the {w}x{h} image")
    return x0, y0, x1, y1


def quad_box(quad):
    """Crop quad as an x0,y0,x1,y1 box if it is an upright whole-pixel
    rectangle (so no resampling is needed), else None."""
    (ax, ay), (bx, by), (cx, cy), (dx, dy) = quad
    if (
        all(float(v).is_integer() for p in quad for v in p)
        and ay == by
        and cy == dy
        and ax == dx
        and bx == cx
        and bx > ax
        and dy > ay
    ):
        return int(ax), int(ay), int(bx), int(dy)
    return None


def quad_bbox(quad, shape):
    """Whole-pixel box around crop quad `quad`, clipped to an image of
    `shape` (rows, cols)."""
    q = np.asarray(quad, float)
    x0, y0 = (int(v) for v in np.floor(q.min(axis=0)))
    x1, y1 = (int(v) for v in np.ceil(q.max(axis=0)))
    return clamp_crop((x0, y0, x1, y1), shape)


def quad_size(quad):
    """Output width and height in pixels for crop quad `quad`: its mean edge
    lengths."""
    q = np.asarray(quad, float)
    side = lambda i, j: np.hypot(*(q[j] - q[i]))
    w = (side(0, 1) + side(3, 2)) / 2
    h = (side(0, 3) + side(1, 2)) / 2
    return max(int(round(w)), 1), max(int(round(h)), 1)


def perspective(src, dst):
    """Coefficients a to h of the perspective map that takes the four x,y
    points `src` to the points `dst`:
    X = (a x + b y + c) / (g x + h y + 1), Y = (d x + e y + f) / (g x + h y + 1).
    """
    rows, rhs = [], []
    for (x, y), (X, Y) in zip(src, dst):
        rows.append([x, y, 1, 0, 0, 0, -X * x, -X * y])
        rhs.append(X)
        rows.append([0, 0, 0, x, y, 1, -Y * x, -Y * y])
        rhs.append(Y)
    return np.linalg.solve(np.array(rows, float), np.array(rhs, float))


def mapped(coeffs, points):
    """The x,y `points` taken through perspective map `coeffs`, as an array."""
    a, b, c, d, e, f, g, h = coeffs
    p = np.asarray(points, float).reshape(-1, 2)
    x, y = p[:, 0], p[:, 1]
    den = g * x + h * y + 1
    return np.stack([(a * x + b * y + c) / den, (d * x + e * y + f) / den], axis=1)


def corners(size):
    """The corners of an image of `size` (w, h), in the order of a crop quad."""
    w, h = size
    return [(0, 0), (w, 0), (w, h), (0, h)]


def output_map(crop, quad, size):
    """The function that takes x,y photo points to pixels of the output
    image, of `size`, for crop box `crop` or crop quad `quad` (or neither)."""
    if quad is not None:
        coeffs = perspective(quad, corners(size))
        return lambda points: mapped(coeffs, points)
    origin = crop[:2] if crop else (0, 0)
    return lambda points: np.asarray(points, float).reshape(-1, 2) - origin


def rotated_box(alpha, angle, pad=0):
    """Crop quad around all visible ink that is an upright rectangle once
    the photo is turned clockwise by `angle` degrees about its centre."""
    ys, xs = np.nonzero(alpha)
    if not len(xs):
        return None
    h, w = alpha.shape
    t = np.radians(angle)
    c, s = np.cos(t), np.sin(t)
    # Pixel corners, relative to the photo centre, in the turned frame.
    px = np.concatenate([xs, xs + 1, xs, xs + 1]) - w / 2
    py = np.concatenate([ys, ys, ys + 1, ys + 1]) - h / 2
    u, v = c * px - s * py, s * px + c * py
    u0, u1, v0, v1 = u.min() - pad, u.max() + pad, v.min() - pad, v.max() + pad
    return [
        [round(float(c * a + s * b + w / 2), 2), round(float(-s * a + c * b + h / 2), 2)]
        for a, b in [(u0, v0), (u1, v0), (u1, v1), (u0, v1)]
    ]


def ink_bbox(alpha, pad=0):
    """Box x0,y0,x1,y1 around all visible ink, grown by `pad` pixels."""
    rows = np.nonzero(alpha.any(axis=1))[0]
    cols = np.nonzero(alpha.any(axis=0))[0]
    if not len(rows):
        return None
    h, w = alpha.shape
    return (
        max(int(cols[0]) - pad, 0),
        max(int(rows[0]) - pad, 0),
        min(int(cols[-1]) + 1 + pad, w),
        min(int(rows[-1]) + 1 + pad, h),
    )


def on_background(image, background):
    """RGBA `image` as it is saved for setting `background`: unchanged when
    transparent; for white, blended over white (RGB, no alpha)."""
    if background != "white":
        return image
    white = Image.new("RGBA", image.size, (255, 255, 255, 255))
    return Image.alpha_composite(white, image).convert("RGB")


# Added images ------------------------------------------------------------------
#
# Other images can be added to an image: each is cleaned by its own settings
# and put down by a matrix (a, b, c, d, e, f) that takes a pixel x,y of its
# cleaned image to the photo point a x + b y + c, d x + e y + f of the image
# it is added to (so it stays where it is by that image's ink when the crop
# changes). Where the crop corrects perspective, the added image is not bent
# along with the photo: it goes into the output by that correction as it is
# at the photo point of its top-left pixel (see link_corners), so it keeps
# its shape. The output is as large as it takes to hold them all.

# No output is larger than this on a side: an image put far away by mistake
# would make it huge.
MAX_SIDE = 30000


def compose(base, layers):
    """RGBA image `base` with the `layers` over it, in order: each an RGBA
    image and the four points of `base` (which can be outside it) that its
    corners go to. The result is the box around them all."""
    xs = [0, base.width] + [x for _, pts in layers for x, _ in pts]
    ys = [0, base.height] + [y for _, pts in layers for _, y in pts]
    x0, y0 = math.floor(min(xs)), math.floor(min(ys))
    w, h = math.ceil(max(xs)) - x0, math.ceil(max(ys)) - y0
    if max(w, h) > MAX_SIDE:
        raise ValueError(
            f"the images together are {w} x {h} pixels, more than "
            f"{MAX_SIDE} on a side; move them closer"
        )
    out = Image.new("RGBA", (w, h), (0, 0, 0, 0))
    out.alpha_composite(base, (-x0, -y0))
    for image, pts in layers:
        # From the output's pixels to the layer's, with the colour
        # premultiplied by alpha so that nothing bleeds in from clear pixels.
        coeffs = perspective([(x - x0, y - y0) for x, y in pts], corners(image.size))
        out.alpha_composite(
            image.convert("RGBa")
            .transform((w, h), Image.Transform.PERSPECTIVE, tuple(coeffs), Image.Resampling.BICUBIC)
            .convert("RGBA")
        )
    return out


def link_corners(matrix, size, crop, quad, out_size):
    """Where the corners of an added image of `size`, put down by `matrix`,
    go in the output (of `out_size`, for crop box `crop` or crop quad
    `quad`): through the matrix to photo points, and on by the output's map,
    which for a quad is taken as it is at the photo point of the image's
    top-left pixel (its linear part there), so that the image stays a
    parallelogram and is not bent by the perspective correction."""
    pts = affine_points(matrix, corners(size))
    if quad is None:
        return output_map(crop, quad, out_size)(pts)
    a, b, c, d, e, f, g, h = perspective(quad, corners(out_size))
    x, y = pts[0]
    w = g * x + h * y + 1
    at = np.array([(a * x + b * y + c) / w, (d * x + e * y + f) / w])
    slope = np.array([[a - g * at[0], b - h * at[0]], [d - g * at[1], e - h * at[1]]]) / w
    return at + (pts - pts[0]) @ slope.T


def render_all(photo, req, links=(), other=None):
    """The cleaned image of `photo` for `req` (a dict of what render takes:
    settings, erase, lassos, keep, keep_areas, local, pen, areas, crop,
    quad), with the images `links` added: each a dict of the `matrix` that
    puts it down and whatever `other` needs to give its photo and what to
    render it with (as `req`)."""

    def one(photo, req, background):
        return photo.render(
            dict(req["settings"], background=background),
            req["erase"],
            req["lassos"],
            req["keep"],
            req["crop"],
            req["quad"],
            req["pen"],
            areas=req["areas"],
            keep_areas=req["keep_areas"],
            local=req["local"],
        )[0]

    if not links:
        return one(photo, req, req["settings"]["background"])
    base = one(photo, req, "transparent")
    crop = None if req["quad"] is not None else clamp_crop(req["crop"], photo.shape)
    layers = []
    for link in links:
        image = one(*other(link), "transparent")
        layers.append(
            (
                image,
                [
                    tuple(p)
                    for p in link_corners(link["matrix"], image.size, crop, req["quad"], base.size)
                ],
            )
        )
    return on_background(compose(base, layers), req["settings"]["background"])


def saved_request(path):
    """What image `path` is rendered with as it was last committed (see
    render_all), or with the default settings if it never was."""
    state = saved_state(path) or {}
    quad, crop = state.get("crop_quad"), state.get("crop")
    if quad and quad_box(quad):
        crop, quad = quad_box(quad), None
    return {
        "settings": state.get("settings") or dict(DEFAULTS),
        "erase": state.get("erase", []),
        "lassos": state.get("erase_lassos", []),
        "keep": state.get("keep_strokes", []),
        "keep_areas": state.get("keep_areas", []),
        "local": state.get("highlight_areas", []),
        "pen": state.get("pen_strokes", []),
        "areas": with_pastes(state.get("move_areas", []), state.get("pasted_images", []), path),
        "crop": None if quad else crop,
        "quad": quad,
    }


def link_path(path, name):
    """The image called `name` in the saved settings of image `path` (a path
    from that image's directory): as named, or the PNG that it has become
    since, if it was a photo then."""
    found = Path(os.path.normpath(path.parent / name))
    return (
        found
        if found.exists() or not found.with_suffix(".png").exists()
        else found.with_suffix(".png")
    )


# Moved areas -------------------------------------------------------------------
#
# A matrix (a, b, c, d, e, f) takes a photo point x,y to
# a x + b y + c, d x + e y + f.


def affine_points(matrix, points):
    """The x,y `points` taken through `matrix`, as an array."""
    a, b, c, d, e, f = matrix
    p = np.asarray(points, float).reshape(-1, 2)
    x, y = p[:, 0], p[:, 1]
    return np.stack([a * x + b * y + c, d * x + e * y + f], axis=1)


def affine_inverse(matrix):
    """The matrix that undoes `matrix`."""
    a, b, c, d, e, f = matrix
    det = a * e - b * d
    ia, ib, id_, ie = e / det, -b / det, -d / det, a / det
    return ia, ib, -(ia * c + ib * f), id_, ie, -(id_ * c + ie * f)


def points_box(points, shape, pad=0):
    """Whole-pixel box x0,y0,x1,y1 around the x,y `points`, grown by `pad`
    and clipped to an image of `shape` (rows, cols); empty (x1 <= x0 or
    y1 <= y0) if they are outside it."""
    p = np.asarray(points, float).reshape(-1, 2)
    h, w = shape
    lo, hi = np.floor(p.min(axis=0)) - pad, np.ceil(p.max(axis=0)) + pad
    return (
        int(min(max(lo[0], 0), w)),
        int(min(max(lo[1], 0), h)),
        int(min(max(hi[0], 0), w)),
        int(min(max(hi[1], 0), h)),
    )


def source_box(box, areas, shape):
    """The box of a photo of `shape` whose ink is needed to make that in
    `box` once `areas` are moved (see move_areas): `box`, and where what is
    moved into it comes from."""
    need = tuple(box)
    for area in reversed(areas):
        if area.get("erase") or "paste" in area:  # (a pasted image is not of the photo)
            continue
        x0, y0, x1, y1 = points_box(affine_points(area["matrix"], area["points"]), shape, 2)
        if max(x0, need[0]) < min(x1, need[2]) and max(y0, need[1]) < min(y1, need[3]):
            sx0, sy0, sx1, sy1 = points_box(area["points"], shape, 2)
            if sx1 > sx0 and sy1 > sy0:
                need = (min(need[0], sx0), min(need[1], sy0), max(need[2], sx1), max(need[3], sy1))
    return need


def move_areas(alpha, color, origin, areas):
    """Move `areas` of the ink, in place: `alpha` is its opacity (0-1) and
    `color` its colour (RGB, 0-255; or None, if only the opacity matters) for
    the part of the photo whose top-left pixel is `origin` (x, y).

    `areas` are in the order they were made, each a dict with the `points`
    around it (x,y in photo pixels) and its `matrix`. The ink inside the
    points is taken out and put down where the matrix takes it, resampled,
    over the ink that is there; what lands outside the part is lost. One with
    `copy` set leaves the ink where it was, too. One with `erase` set has no
    matrix: its ink is only taken out. Each works on the
    image as the ones before it left it. One with `paste` is a pasted image
    (see pasted_planes): the picture in the file `image` is put down, as it
    is, where the matrix takes its pixels, over the ink that is there then;
    the areas after it move and erase it like the rest.
    """
    shape, (ox, oy) = alpha.shape, origin

    def put(planes, m, x0, y0, pts):
        """Put the `planes` (opacity, and the colours multiplied by it) of a
        piece whose corner is at x0,y0 down where matrix `m` (for points
        counted from the part's corner) takes its outline `pts`."""
        dx0, dy0, dx1, dy1 = points_box(affine_points(m, pts), shape, 2)
        if dx1 <= dx0 or dy1 <= dy0:
            return
        # Each pixel of where it goes, counted from that box's corner, comes
        # from this point of the piece, counted from its corner.
        ia, ib, ic, id_, ie, if_ = affine_inverse(m)
        coeffs = (ia, ib, ia * dx0 + ib * dy0 + ic - x0, id_, ie, id_ * dx0 + ie * dy0 + if_ - y0)
        # Scaled down a lot, it is smoothed first, for the detail that the
        # resampling would otherwise turn into noise.
        scale = float(np.sqrt(abs(m[0] * m[4] - m[1] * m[3])))
        sigma = 0.5 * (1 / scale - 1) if scale < 0.75 else 0

        def warp(plane):
            if sigma:
                plane = ndi.gaussian_filter(plane, sigma)
            return np.asarray(
                Image.fromarray(plane.astype(np.float32)).transform(
                    (dx1 - dx0, dy1 - dy0), Image.Transform.AFFINE, coeffs, Image.Resampling.BICUBIC
                )
            )

        warped = list(POOL.map(warp, planes))
        top = np.clip(warped[0], 0, 1)
        dst = (slice(dy0, dy1), slice(dx0, dx1))
        rest = alpha[dst] * (1 - top)  # what still shows of the ink underneath
        out = top + rest
        if color is not None:
            there = color[dst]
            for ch in range(3):
                mixed = (np.clip(warped[ch + 1], 0, None) + there[..., ch] * rest) / np.maximum(
                    out, 1e-6
                )
                there[..., ch] = np.where(top > 0, np.clip(mixed.round(), 0, 255), there[..., ch])
        alpha[dst] = out

    for area in areas:
        if "paste" in area:
            planes = pasted_planes(area.get("image"))
            if planes is None:
                continue
            a, b, c, d, e, f = area["matrix"]
            ph, pw = planes[0].shape
            put(
                planes if color is not None else planes[:1],
                (a, b, c - ox, d, e, f - oy),
                0,
                0,
                corners((pw, ph)),
            )
            continue
        pts = np.asarray(area["points"], float) - (ox, oy)
        x0, y0, x1, y1 = points_box(pts, shape)
        if x1 <= x0 or y1 <= y0:
            continue
        win = (slice(y0, y1), slice(x0, x1))
        inside = polygon_mask((y1 - y0, x1 - x0), pts - (x0, y0))
        piece = np.where(inside, alpha[win], 0).astype(np.float32)
        if not area.get("copy"):
            alpha[win][inside] = 0
        if area.get("erase") or not piece.any():
            continue
        # The matrix for points counted from the part's corner.
        a, b, c, d, e, f = area["matrix"]
        m = (a, b, a * ox + b * oy + c - ox, d, e, d * ox + e * oy + f - oy)
        # Colour multiplied by opacity, so that clear pixels do not bleed in.
        planes = [piece]
        if color is not None:
            planes += [color[win][..., ch] * piece for ch in range(3)]
        put(planes, m, x0, y0, pts)


# Pasted images -------------------------------------------------------------------
#
# A picture that is pasted (or dropped) into an image goes into it as it is:
# nothing cleans it. It is put down among the moved areas (see move_areas),
# so what is done to the image after it is done to it too. Its file, a PNG
# named by what is in it, is in ~/.cache until the image is committed with
# it, and from then on next to the image, in .edit_image_originals/pasted/.

PASTED_DIR = "pasted"
PASTED_CACHE = (
    Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache") / "scan_image" / PASTED_DIR
)
PASTED_NAME = re.compile(r"[0-9a-f]{16,64}\.png")


def pasted_path(path, file):
    """Where the pasted image called `file` of image `path` is: next to the
    image, or not committed yet. None if `file` is no name of one."""
    if not isinstance(file, str) or not PASTED_NAME.fullmatch(file):
        return None
    kept = originals_dir(path) / PASTED_DIR / file
    return kept if kept.exists() else PASTED_CACHE / file


def keep_pasted(data):
    """Take a picture (the bytes of an image file) in as a pasted image:
    returns the name of its file and its size (w, h). ValueError if it is
    no picture."""
    try:
        image = Image.open(io.BytesIO(data))
        image = ImageOps.exif_transpose(image).convert("RGBA")
    except Exception as e:  # (PIL raises all sorts for what it cannot read)
        raise ValueError(f"that is not a picture: {e}") from None
    if max(image.size) > MAX_SIDE:
        raise ValueError(
            f"the picture is {image.width} x {image.height} pixels, more than {MAX_SIDE} on a side"
        )
    buf = io.BytesIO()
    image.save(buf, format="PNG")
    file = hashlib.sha256(buf.getvalue()).hexdigest()[:24] + ".png"
    PASTED_CACHE.mkdir(parents=True, exist_ok=True)
    if not (PASTED_CACHE / file).exists():
        tmp = PASTED_CACHE / (file + ".tmp")
        tmp.write_bytes(buf.getvalue())
        tmp.replace(PASTED_CACHE / file)
    return file, image.size


_pasted = {}  # file -> (its date, its planes): the few that were last used


def pasted_planes(file):
    """The picture in `file` (a path) as float planes: its opacity (0-1) and
    its red, green and blue (0-255) multiplied by that. None if it cannot be
    read (it is then left out of the image)."""
    try:
        key = (str(file), os.stat(file).st_mtime_ns)
        if _pasted.get(key[0], (None,))[0] != key[1]:
            rgba = np.asarray(Image.open(file).convert("RGBA"), np.float32)
            a = rgba[..., 3] / 255
            while len(_pasted) >= 8:
                del _pasted[next(iter(_pasted))]
            _pasted[key[0]] = (key[1], [a] + [rgba[..., ch] * a for ch in range(3)])
        return _pasted[key[0]][1]
    except (OSError, TypeError, ValueError) as e:
        print(f"warning: pasted image {file} is left out: {e}", file=sys.stderr)
        return None


def as_paste(value):
    """`value` as a pasted image (a dict with its `file`, its `size`, the
    `matrix` that puts it down and how many of the moved areas it comes
    `after`), or None if it is not one."""
    if (
        not isinstance(value, dict)
        or not isinstance(value.get("file"), str)
        or not PASTED_NAME.fullmatch(value["file"])
    ):
        return None
    try:
        w, h = (int(v) for v in value.get("size"))
    except (TypeError, ValueError, OverflowError):
        return None
    try:
        after = max(int(value.get("after")), 0)
    except (TypeError, ValueError, OverflowError):
        after = 1 << 30  # (after them all)
    matrix = as_area({"points": [[0, 0], [1, 0], [0, 1]], "matrix": value.get("matrix")})
    if not matrix or not 0 < w <= MAX_SIDE or not 0 < h <= MAX_SIDE:
        return None
    return {"file": value["file"], "size": [w, h], "matrix": matrix["matrix"], "after": after}


def with_pastes(areas, pastes, path=None):
    """The moved `areas` with the pasted images `pastes` (see as_paste)
    among them, each where it comes (as move_areas takes them; for image
    `path`, with where its file is)."""
    out, pastes = [], sorted(pastes, key=lambda k: min(k["after"], len(areas)))  # (stable)
    for n in range(len(areas) + 1):
        while pastes and min(pastes[0]["after"], len(areas)) == n:
            k = pastes.pop(0)
            w, h = k["size"]
            out.append(
                {
                    "paste": k["file"],
                    "size": [w, h],
                    "matrix": k["matrix"],
                    "points": [[0, 0], [w, 0], [w, h], [0, h]],
                    **({"image": pasted_path(path, k["file"])} if path else {}),
                }
            )
        out.extend(areas[n : n + 1])
    return out


def found_pastes(areas, path):
    """`areas` (see with_pastes) with where the files of the pasted images
    among them are, for image `path`."""
    return [{**k, "image": pasted_path(path, k["paste"])} if "paste" in k else k for k in areas]


def without_pastes(areas):
    """What with_pastes put together, apart again: the moved areas, and the
    pasted images."""
    moved, pastes = [], []
    for k in areas:
        if "paste" in k:
            pastes.append(
                {
                    "file": k["paste"],
                    "size": list(k["size"]),
                    "matrix": list(k["matrix"]),
                    "after": len(moved),
                }
            )
        else:
            moved.append(k)
    return moved, pastes


# Pen strokes --------------------------------------------------------------------


def pen_layer(size, strokes, to_output):
    """The pen strokes as an RGBA image of `size` (w, h), with its colours
    multiplied by its alpha.

    `strokes` are in the order they were made: each a dict with the pen
    `width`, its `color` ("#rrggbb") and the `points` of its centre line
    (x,y in photo pixels, which `to_output` takes to pixels of the image),
    with round ends and joints. One with `erase` set is of the eraser
    instead: it takes away from the strokes before it. One with a `feather`
    fades out to either side of its edge, as a Gaussian of that many pixels.
    """
    layer = Image.new("RGBA", size, (0, 0, 0, 0))
    for s in strokes:
        pts, r = to_output(s["points"]), s["width"] / 2
        soft = s.get("feather", 0)
        x0, y0 = (max(int(v), 0) for v in np.floor(pts.min(axis=0) - r - 3 * soft - 1))
        x1, y1 = (min(int(v), n) for v, n in zip(np.ceil(pts.max(axis=0) + r + 3 * soft + 1), size))
        if x1 <= x0 or y1 <= y0:
            continue
        # Drawn larger and scaled down, for smooth edges.
        ss = 4 if (x1 - x0) * (y1 - y0) <= 4e6 else 2
        mask = Image.new("L", ((x1 - x0) * ss, (y1 - y0) * ss), 0)
        draw = ImageDraw.Draw(mask)
        line, R = [((x - x0) * ss, (y - y0) * ss) for x, y in pts], r * ss
        if len(line) > 1:
            draw.line(line, fill=255, width=max(int(round(2 * R)), 1))
        for x, y in line:
            draw.ellipse((x - R, y - R, x + R, y + R), fill=255)
        ink = (0, 0, 0, 0) if s.get("erase") else (*bytes.fromhex(s["color"][1:]), 255)
        # Pasting blends all four channels: over a layer multiplied by its
        # alpha, that is the stroke painted over it, or taken away from it.
        mask = mask.reduce(ss)
        if soft:
            mask = mask.filter(ImageFilter.GaussianBlur(soft))
        layer.paste(ink, (x0, y0), mask)
    return layer


def draw_pen(image, strokes, to_output):
    """Cleaned `image` (RGB, or RGBA) with the pen `strokes` drawn over it
    (see pen_layer)."""
    layer = pen_layer(image.size, strokes, to_output)
    box = layer.getbbox()
    if not box:
        return image
    top = np.asarray(layer.crop(box)).astype(np.float32)
    under = np.asarray(image.crop(box)).astype(np.float32)
    through = 1 - top[..., 3:] / 255
    if image.mode == "RGB":
        out = top[..., :3] + under * through
    else:
        rest = under[..., 3:] * through  # alpha left of what is underneath
        alpha = top[..., 3:] + rest
        out = np.concatenate(
            [(top[..., :3] * 255 + under[..., :3] * rest) / np.maximum(alpha, 1e-6), alpha], axis=-1
        )
    image = image.copy()
    image.paste(Image.fromarray(np.clip(out.round(), 0, 255).astype(np.uint8)), box[:2])
    return image


# A highlighted part blends into the rest of the image over about this share
# of the width of the brush it was painted with, to either side of its edge
# (strokes of before they had a `feather` of their own).
FEATHER = 0.2


# A stroke with a feather counts fully under itself: it is this many of its
# sigmas wider, to each side, before it fades out.
FEATHER_GROW = 2


def feathered(shape, strokes, sigma):
    """How much brush `strokes` (see keep_mask) count at each pixel of an
    image of `shape` (rows, cols), 0-1.

    A stroke with a `feather` counts fully where it was painted and fades
    out around that, as a Gaussian of that many pixels does (0: not at
    all); an eraser's stroke takes away from those before it the same way.
    Strokes of before they had one fade out to either side of their edge
    instead, all of them as a Gaussian of `sigma` pixels: so with none that
    has a feather, the result is what it was then.
    """
    if not any("feather" in k for k in strokes):
        return ndi.gaussian_filter(keep_mask(shape, strokes), sigma, mode="constant")
    weight = np.zeros(shape, np.float32)
    for k in strokes:
        soft = k.get("feather", sigma)
        width = k["width"] + (2 * FEATHER_GROW * soft if "feather" in k else 0)
        r = width / 2 + 3 * soft + 2
        xs, ys = zip(*k["points"])
        x0, y0 = max(int(min(xs) - r), 0), max(int(min(ys) - r), 0)
        x1, y1 = min(int(max(xs) + r) + 1, shape[1]), min(int(max(ys) + r) + 1, shape[0])
        if x1 <= x0 or y1 <= y0:
            continue
        pts = [(x - x0, y - y0) for x, y in k["points"]]
        one = keep_mask((y1 - y0, x1 - x0), [{"width": width, "points": pts}])
        if soft:
            one = ndi.gaussian_filter(one, soft, mode="constant")
            if "feather" in k:  # all of it where it was painted (it is nearly so there)
                np.maximum(
                    one,
                    keep_mask((y1 - y0, x1 - x0), [{"width": k["width"], "points": pts}]),
                    out=one,
                )
        there = weight[y0:y1, x0:x1]
        there[:] = there * (1 - one) if k.get("erase") else np.maximum(there, one)
    return weight


# The settings that a highlighted part has of its own.
LOCAL_SETTINGS = ("floor", "core", "min_area")

# Settings from highlights -------------------------------------------------------

# How much more a pixel of a speck that shows counts than one of ink lost.
NOISE_WEIGHT = 10
# Paper is judged this far (in pixels) from any ink, clear of stroke edges.
PAPER_GAP = 6
# floor is this many standard deviations of the paper's darkness above its
# median: about 1 paper pixel in 200 is darker.
PAPER_SIGMAS = 2.5
# Blobs count as near a darkness level if their darkest pixel is within this.
PEAK_NEAR = 0.04
# A faint blob up to this many times the usual size of the faint blobs is a
# speck; a larger one is a faint stroke.
SPECK_SIZES = 3
# core is as high as it can be while showing all but this share of the ink
# that the best choice shows.
INK_SLACK = 0.02
# core is at least this much above floor: stroke edges fade over that range,
# and come out hard and jagged over less.
SOFT_EDGE = 0.12


def region_mask(shape, erase=(), lassos=(), crop=None, quad=None):
    """Boolean mask of the pixels of an image of `shape` (rows, cols) that can
    reach the output: inside the crop box or quad, outside the erase areas."""
    if quad is not None:
        region = polygon_mask(shape, quad).copy()
    elif crop is not None:
        x0, y0, x1, y1 = clamp_crop(crop, shape)
        region = np.zeros(shape, bool)
        region[y0:y1, x0:x1] = True
    else:
        region = np.ones(shape, bool)
    for x0, y0, x1, y1 in erase:
        region[max(y0, 0) : max(y1, 0), max(x0, 0) : max(x1, 0)] = False
    for points in lassos:
        region[polygon_mask(shape, points)] = False
    return region


def split_level(values, lo, hi, bins=100):
    """The level between `lo` and `hi` that best splits `values` into a light
    and a dark group (Otsu's method: the largest variance between them)."""
    counts, edges = np.histogram(values, bins=bins, range=(0, 1))
    mid = (edges[:-1] + edges[1:]) / 2
    n0, s0 = np.cumsum(counts), np.cumsum(counts * mid)
    n1, s1 = n0[-1] - n0, s0[-1] - s0
    between = n0 * n1 * (s0 / np.maximum(n0, 1) - s1 / np.maximum(n1, 1)) ** 2
    between[(edges[1:] < lo - 1e-9) | (edges[1:] > hi + 1e-9)] = -1
    return float(edges[1:][np.argmax(between)])


def blob_peaks(dark, labels, n):
    """The darkness of the darkest pixel of each of the `n` blobs of label
    image `labels` (blob i: entry i - 1)."""
    peaks = np.zeros(n + 1, np.float32)
    np.maximum.at(peaks, labels.ravel(), dark.ravel())
    return peaks[1:]


def optimize_settings(dark, marked, region, edge_px=SETTINGS["edge_px"]["default"]):
    """The settings that take the specks out of a highlighted part and show
    its ink best: a dict of floor, core and min_area (the settings that a
    highlighted part has of its own), with a one-line description of what was
    found.

    `dark` is the darkness map, `marked` the highlighted part (see
    keep_mask), `region` the pixels that count (see region_mask) and
    `edge_px` the setting. Raises ValueError if there is nothing to go on.

    A highlight is where the user sees something wrong, such as specks (grid
    dots, dust, writing that shows through). There may be nothing but specks
    under it, so ink and specks are told apart by the whole image:
      - floor is the darkness that the paper under the highlight stays
        under: PAPER_SIGMAS standard deviations above the median of the
        paper pixels there that are clear of any ink. Below it, strokes get
        a grey rim of paper; above it, they lose their soft edges.
      - What is darker than floor falls into blobs, each as dark as its
        darkest pixel: pen strokes are dark, specks faint, and few blobs are
        in between. The blobs fainter than that gap, and no larger than
        SPECK_SIZES times the usual one of them, are the specks (a large
        faint blob is a faint stroke); the others are the ink.
      - core and min_area are chosen together, by what they show under the
        highlight: the ink pixels shown (within edge_px of solid ink in a
        blob of min_area or more) less NOISE_WEIGHT times the solid pixels
        of specks. A low core keeps faint strokes whole, but leaves more of
        each speck for min_area to remove, and makes strokes bolder and
        harder edged. So core is the highest level, from SOFT_EDGE above
        floor up to the gap, that scores within INK_SLACK of the ink there
        from the best, with the min_area that is best for it.
    """
    inside = (marked > 0.5) & region
    if not inside.any():
        raise ValueError("nothing is highlighted inside the crop")
    rows, cols = np.nonzero(region.any(axis=1))[0], np.nonzero(region.any(axis=0))[0]
    sub = (slice(rows[0], rows[-1] + 1), slice(cols[0], cols[-1] + 1))
    dark, inside, region = dark[sub], inside[sub], region[sub]
    values = dark[region]
    split = split_level(values, 0.05, 0.95)
    if not (values > split).any():
        raise ValueError("there is no ink in the image")

    spec = SETTINGS["floor"]
    inkish = by_rows(
        lambda r: ndi.binary_dilation(dark[r] > split, iterations=PAPER_GAP),
        dark.shape[0],
        PAPER_GAP,
    )

    def paper_level(where):
        paper = dark[where & ~inkish]
        if paper.size < 100:  # hardly any paper
            return 0.0
        middle, high = np.percentile(paper, (50, 84.13))  # the median, and 1 sigma above
        return float(np.ceil((middle + PAPER_SIGMAS * (high - middle)) * 100) / 100)

    floor = paper_level(inside)
    floor = round(min(max(floor, spec["min"]), spec["max"], split), 2)

    # Blobs darker than the paper, how dark each gets, and the gap between
    # the faint ones and the ink.
    eight = np.ones((3, 3))
    blobs, n = ndi.label((dark > floor) & region, structure=eight)
    sizes = np.bincount(blobs.ravel())[1:]
    peaks = blob_peaks(dark, blobs, n)
    ink = float(np.median(values[values > split]))  # how dark the ink is
    spec = SETTINGS["core"]
    lowest = max(floor + SOFT_EDGE, spec["min"])
    levels = np.arange(round(lowest * 100), round(min(ink, spec["max"]) * 100) + 1) / 100
    if not len(levels):
        core = round(float(min(max(split, spec["min"]), spec["max"])), 2)
        return (
            {"floor": floor, "core": core, "min_area": 1},
            f"paper is lighter than {floor:g}, ink darker than {core:g}",
        )
    counted = np.sort(peaks[sizes >= 4])
    near = np.searchsorted(counted, levels + PEAK_NEAR, "right") - np.searchsorted(
        counted, levels - PEAK_NEAR, "left"
    )
    gap = levels[near <= 1.5 * near.min() + 1]
    gap = float(gap[np.argmin(np.abs(gap - split))])
    faint = peaks < gap
    usual = np.median(sizes[faint & (sizes >= 4)]) if (faint & (sizes >= 4)).any() else 0
    speck = np.concatenate(([False], faint & (sizes <= SPECK_SIZES * usual)))

    # The cores to try, and the ink there is to show: what the lowest makes solid.
    tried = np.unique(np.round(np.r_[np.arange(max(lowest, split - 0.1), gap, 0.03), gap], 2))
    wanted = (dark > tried[0]) & region & ~speck[blobs]
    total = max(int((wanted & inside).sum()), 1)
    reach = 2 * edge_px + 1

    def choice(core):
        """The best min_area for `core`, and its score."""
        solid, n = ndi.label((dark > core) & region, structure=eight)
        if not n:
            return -np.inf, 1
        # The solid blobs numbered by size, the largest last, so that an ink
        # pixel near several of them counts for the largest: a fragment next
        # to a stroke shows nothing that the stroke does not.
        areas = np.bincount(solid.ravel(), minlength=n + 1)[1:]
        order = np.argsort(areas, kind="stable")
        number = np.zeros(n + 1, np.int32)
        number[order + 1] = np.arange(1, n + 1)
        solid, areas = number[solid], areas[order]
        # Whether each one is (part of) a speck, and what of it and of the
        # ink it shows is under the highlight. (A solid blob is inside one
        # blob: the one at any of its pixels.)
        within = np.zeros(n + 1, blobs.dtype)
        within[solid.ravel()] = blobs.ravel()
        specks = speck[within[1:]]
        shows = np.bincount(
            ndi.maximum_filter(solid, size=reach)[wanted & inside], minlength=n + 1
        )[1:]
        under = np.bincount(solid[inside], minlength=n + 1)[1:]
        gain = np.where(specks, -float(NOISE_WEIGHT) * under, shows)
        # The score of keeping the blobs from each size up; the smallest of
        # the best sizes (all blobs is min_area 1).
        score = np.cumsum(gain[::-1])[::-1]
        sizes = np.nonzero(np.r_[True, areas[1:] != areas[:-1]])[0]
        i = int(sizes[np.argmax(score[sizes])])
        return float(score[i]), int(areas[i]) if i else 1

    found = list(POOL.map(choice, tried))
    best = max(score for score, _ in found)
    core, (_, min_area) = [
        (c, f) for c, f in zip(tried, found) if f[0] >= best - INK_SLACK * total
    ][-1]
    core, min_area = round(float(core), 2), min(min_area, SETTINGS["min_area"]["max"])
    what = f"paper is lighter than {floor:g}, ink darker than {core:g}"
    if min_area > 1:
        what += f"; blobs under {min_area} px are specks"
    return {"floor": floor, "core": core, "min_area": min_area}, what


def clear_settings(dark, marked, region, edge_px, floor):
    """The settings with which nothing shows in a highlighted part that has
    nothing to show (specks only: a subtractive highlight), as
    optimize_settings gives them, with what was found.

    Nothing shows where nothing is solid ink: so core is just above the
    darkest pixel under the highlight (and within `edge_px` of it, which a
    blob next to it would reach). What is darker than core can be, a blob of
    which stays solid, is too small with min_area above the largest of
    them. `floor` is the setting of the rest of the image, which holds for
    what shows around the highlight's edge.
    """
    inside = (marked > 0.5) & region
    if not inside.any():
        raise ValueError("nothing is highlighted inside the crop")
    rows, cols = np.nonzero(inside.any(axis=1))[0], np.nonzero(inside.any(axis=0))[0]
    more = edge_px + 1
    sub = (
        slice(max(rows[0] - more, 0), rows[-1] + 1 + more),
        slice(max(cols[0] - more, 0), cols[-1] + 1 + more),
    )
    dark, inside = dark[sub], inside[sub]
    near = ndi.binary_dilation(inside, iterations=more)
    spec = SETTINGS["core"]
    top = float(dark[near].max())
    core = round(float(min(max(np.floor(top * 100 + 1) / 100, spec["min"]), spec["max"])), 2)
    min_area = 1
    if top > core:  # darker than core can be: by size, then
        labels, areas = ink_blobs(dark, core)
        found = np.unique(labels[near])
        min_area = int(areas[found[found > 0] - 1].max()) + 1
    floor = round(min(floor, core - 0.01), 2)
    what = (
        f"nothing there is darker than {top:.2f}"
        if min_area == 1
        else f"its marks are of up to {min_area - 1} px"
    ) + ": all of it is taken out"
    return {"floor": floor, "core": core, "min_area": min_area}, what


# Cleaning a photo -------------------------------------------------------------

# How much more than what the GUI shows of the cleaned image is made, on each
# side, as a share of what it shows: panning a little needs no new image.
VIEW_MARGIN = 0.5


def view_region(view, size):
    """The part x0,y0,x1,y1 of an output image of `size` (w, h) to make for
    the GUI's `view`, and the whole number to reduce it by.

    `view` is a dict with the `scale` of the image on screen (screen pixels
    per image pixel) and the `box` of it that shows (in output pixels; None:
    all of it); None is the whole image as it is.
    """
    w, h = size
    if not view:
        return (0, 0, w, h), 1
    k = int(min(max(1 / max(view["scale"], 1e-6), 1), 64))
    x0, y0, x1, y1 = view["box"] or (0, 0, w, h)
    mx, my = (x1 - x0) * VIEW_MARGIN, (y1 - y0) * VIEW_MARGIN
    x0, y0 = (max(int((v - m) // k) * k, 0) for v, m in ((x0, mx), (y0, my)))
    x1, y1 = (min(int(-(-(v + m) // k)) * k, n) for v, m, n in ((x1, mx, w), (y1, my, h)))
    if x1 <= x0 or y1 <= y0:  # nothing of it shows
        return (0, 0, min(k, w), min(k, h)), k
    return (x0, y0, x1, y1), k


class Photo:
    """A flattened photo and the steps of cleaning it.

    Each step is kept with what it was last made for, so that a change to
    one setting redoes only what depends on it: the GUI asks for the image
    again on every move of a slider.
    """

    def __init__(self, flat):
        self.flat = flat
        self.dark = darkness(flat)
        self.shape = self.dark.shape
        self.steps = {}  # step name -> (what it was made for, result)
        self.parts = {}  # highlighted part (see local) -> what it shows
        self.making = {}  # step name -> lock held while it is made
        self.lock = threading.Lock()

    def step(self, name, key, make):
        """The result of step `name` for `key`: the one kept, or made anew
        (once, also when several requests want it at the same time)."""
        with self.lock:
            making = self.making.setdefault(name, threading.Lock())
        with making:
            with self.lock:
                hit = self.steps.get(name)
            if hit is not None and hit[0] == key:
                return hit[1]
            value = make()
            with self.lock:
                self.steps[name] = (key, value)
            return value

    def forget(self):
        """Drop the kept steps (they take a few times the photo's memory)."""
        with self.lock:
            self.steps.clear()

    def blobs(self, core):
        """The solid ink blobs for `core` (see ink_blobs)."""
        return self.step("blobs", core, lambda: ink_blobs(self.dark, core))

    def near(self, core, min_area, edge_px):
        """Mask of the pixels within `edge_px` of solid ink in blobs of at
        least `min_area` pixels."""

        def make():
            labels, areas = self.blobs(core)
            big = np.concatenate(([False], areas >= min_area))

            def part(rows):
                solid = big[labels[rows]]
                return ndi.binary_dilation(solid, iterations=edge_px) if edge_px else solid

            return by_rows(part, self.shape[0], edge_px)

        return self.step("near", (core, min_area, edge_px), make)

    def fill(self, settings):
        """The masks of shade_fill and `filled` with slightly soft edges
        (0-1), or None without fill_px."""
        key = tuple(settings[k] for k in ("core", "floor", "fill_px", "min_area"))
        if not settings["fill_px"]:
            return None

        def make():
            masks = shade_fill(self.flat, self.dark, *key)
            return (*masks, ndi.gaussian_filter(masks[2].astype(np.float32), 0.7))

        return self.step("fill", key, make)

    def gone(self, erase, lassos):
        """Mask of the erase boxes and lassos, or None without any."""
        if not erase and not lassos:
            return None

        def make():
            gone = np.zeros(self.shape, bool)
            for x0, y0, x1, y1 in erase:
                gone[max(y0, 0) : max(y1, 0), max(x0, 0) : max(x1, 0)] = True
            for points in lassos:
                gone |= polygon_mask(self.shape, points)
            return gone

        return self.step("gone", json.dumps([erase, lassos]), make)

    def kept(self, keep, keep_areas=()):
        """The part that is kept: inside the `keep_areas` or under the `keep`
        strokes (see keep_mask), or None if all of the photo is."""
        return self.step(
            "kept", json.dumps([keep, keep_areas]), lambda: keep_mask(self.shape, keep, keep_areas)
        )

    def marked(self, highlights):
        """The highlighted part (see keep_mask), or None without highlights."""
        return self.step(
            "marked", json.dumps(highlights), lambda: keep_mask(self.shape, highlights)
        )

    def local(self, part, edge_px):
        """What highlighted part `part` shows (a dict of its `strokes`, see
        keep_mask, and its own floor, core and min_area): its box x0,y0,x1,y1
        in the photo, how much it counts at each pixel of it (0-1: all of it
        under the strokes, fading out around them by each stroke's `feather`,
        or else around their edge over FEATHER of the brush width; see
        feathered),
        and the ink opacity by its settings there. None if nothing of it is
        in the photo. (A part with `subtract` is one that has nothing to
        show: its settings are such that nothing shows, see clear_settings.)"""
        key = json.dumps([part, edge_px])
        with self.lock:
            if key in self.parts:
                return self.parts[key]
        brush = [k for k in part["strokes"] if not k.get("erase")]
        # How far each stroke fades out: its own `feather`, or what all of
        # them had before strokes had one.
        sigma = max(FEATHER * float(np.median([k["width"] for k in brush])), 2.0)
        reach = max(k["width"] / 2 + (3 + FEATHER_GROW) * k.get("feather", sigma) for k in brush)
        xs, ys = zip(*(p for k in brush for p in k["points"]))
        h, w = self.shape
        x0, y0 = max(int(min(xs) - reach), 0), max(int(min(ys) - reach), 0)
        x1, y1 = min(int(max(xs) + reach) + 1, w), min(int(max(ys) + reach) + 1, h)
        found = None
        if x1 > x0 and y1 > y0:
            moved = [
                {**k, "points": [(x - x0, y - y0) for x, y in k["points"]]} for k in part["strokes"]
            ]
            weight = feathered((y1 - y0, x1 - x0), moved, sigma)
            # The blobs are those of more of the photo, so that one that
            # leaves the box is not taken for a small one.
            core, floor, min_area = part["core"], part["floor"], part["min_area"]
            more = max(64, int(min_area)) + edge_px
            mx0, my0 = max(x0 - more, 0), max(y0 - more, 0)
            dark = self.dark[my0 : min(y1 + more, h), mx0 : min(x1 + more, w)]
            labels, areas = ink_blobs(dark, core)
            solid = np.concatenate(([False], areas >= min_area))[labels]
            if edge_px:
                solid = ndi.binary_dilation(solid, iterations=edge_px)
            alpha = np.clip((dark - floor) / max(core - floor, 1e-6), 0, 1) * solid
            alpha = alpha[y0 - my0 : y1 - my0, x0 - mx0 : x1 - mx0].astype(np.float32)
            found = (x0, y0, x1, y1), weight.astype(np.float32), alpha
        with self.lock:
            if len(self.parts) > 200:
                self.parts.clear()
            self.parts[key] = found
        return found

    def alpha(self, box, settings, erase=(), lassos=(), keep=(), keep_areas=(), local=()):
        """Ink opacity (0-1) of the photo pixels in `box` (x0,y0,x1,y1).

        It follows the darkness, from `floor` to `core`, within `edge_px` of
        solid ink; in the highlighted parts `local`, by their own settings
        (see local), in the order given. Filled areas (see shade_fill) are
        opaque, with slightly soft edges. With `keep_areas` (polygons of x,y points) or `keep`
        strokes (see keep_mask), everything outside them is blanked out; so
        are the `erase` boxes and `lassos` (polygons too), also inside them.
        """
        core, floor = settings["core"], settings["floor"]
        sub = (slice(box[1], box[3]), slice(box[0], box[2]))
        dark = self.dark[sub]
        near = self.near(core, settings["min_area"], settings["edge_px"])[sub]
        fill, gone = self.fill(settings), self.gone(erase, lassos)
        kept = self.kept(keep, keep_areas)
        parts = [p for p in (self.local(p, settings["edge_px"]) for p in local) if p]

        def part(rows):
            alpha = np.clip((dark[rows] - floor) / max(core - floor, 1e-6), 0, 1) * near[rows]
            for (px0, py0, px1, py1), weight, own in parts:
                x0, x1 = max(px0, box[0]), min(px1, box[2])
                y0, y1 = max(py0, box[1] + rows.start), min(py1, box[1] + rows.stop)
                if x0 < x1 and y0 < y1:
                    there = alpha[
                        y0 - box[1] - rows.start : y1 - box[1] - rows.start,
                        x0 - box[0] : x1 - box[0],
                    ]
                    of = (slice(y0 - py0, y1 - py0), slice(x0 - px0, x1 - px0))
                    there += weight[of] * (own[of] - there)
            if fill is not None:
                alpha = np.maximum(alpha, fill[3][sub][rows])
            if gone is not None:
                alpha[gone[sub][rows]] = 0
            if kept is not None:
                alpha *= kept[sub][rows]
            return alpha

        return by_rows(part, dark.shape[0])

    def balance(self, settings, erase=(), lassos=(), keep=(), crop=None, quad=None, keep_areas=()):
        """The tint of the main ink to take out (see ink_balance), as far as
        setting `black` says, or None for none. The main ink is that of the
        part that reaches the output: in the crop, kept, not erased."""
        strength = settings["black"]
        if not strength:
            return None

        def make():
            # Every other pixel each way is plenty to go by.
            ink = region_mask(self.shape, erase, lassos, crop, quad)[::2, ::2]
            ink &= self.dark[::2, ::2] > settings["core"]
            kept = self.kept(keep, keep_areas)
            if kept is not None:
                ink &= kept[::2, ::2] > 0.5
            return ink_balance(self.flat[::2, ::2], self.dark[::2, ::2], ink)

        shares = self.step(
            "balance",
            json.dumps([settings["core"], erase, lassos, keep, keep_areas, crop, quad]),
            make,
        )
        return shares and tuple(1 - strength * (1 - v) for v in shares)

    def color(self, box, settings, balance=None):
        """Ink colour (RGB, 0-255) of the photo pixels in `box` (see
        ink_hue), with the tint `balance` taken out (see ink_balance) and
        filled areas (see shade_fill) in the smoothed colour of their
        shading."""
        sub = (slice(box[1], box[3]), slice(box[0], box[2]))
        fill = self.fill(settings)

        def make():
            hue = self.step(
                "hue",
                (box, balance),
                lambda: ink_hue(self.flat[sub], self.dark[sub], balance=balance),
            )
            color = saturated(hue, settings["saturation"])
            if fill is not None and fill[2][sub].any():
                shaded, lines, filled = (m[sub] for m in fill[:3])
                color[filled] = fill_color(color, fill_source(shaded, lines))[filled]
            return by_rows(
                lambda rows: (color[rows] * 255).round().astype(np.uint8), color.shape[0]
            )

        key = (
            box,
            balance,
            settings["saturation"],
            fill is not None
            and tuple(settings[k] for k in ("core", "floor", "fill_px", "min_area")),
        )
        return self.step("color", key, make)

    def ink(self, box, masks, balance=None, areas=()):
        """The ink of the photo pixels in `box` once `areas` are moved (see
        move_areas): its opacity (see alpha, which takes `masks` after the
        box) and its colour (see color)."""
        if not areas:
            return self.alpha(box, *masks), self.color(box, masks[0], balance)
        need = source_box(box, areas, self.shape)
        alpha = self.alpha(need, *masks)
        color = self.color(need, masks[0], balance).copy()  # the step keeps its own
        move_areas(alpha, color, need[:2], areas)
        sub = (slice(box[1] - need[1], box[3] - need[1]), slice(box[0] - need[0], box[2] - need[0]))
        return alpha[sub], color[sub]

    def warped(self, quad, size, region, k, balance, masks, areas=()):
        """The part `region` of the RGBA image of `size` (w, h) that crop
        quad `quad` is resampled into, reduced by the whole number `k`
        (`balance`, `masks`, `areas`: what ink takes)."""
        rx0, ry0, rx1, ry1 = region
        # The part of the photo that is needed, with a margin for the
        # resampling and the colour's filter.
        there = mapped(
            perspective(corners(size), quad), [(rx0, ry0), (rx1, ry0), (rx1, ry1), (rx0, ry1)]
        )
        x0, y0, x1, y1 = quad_bbox(there, self.shape)
        h, w = self.shape
        box = max(x0 - 8, 0), max(y0 - 8, 0), min(x1 + 8, w), min(y1 + 8, h)
        alpha, color = self.ink(box, masks, balance, areas)
        # Resample each channel in floating point, with colour premultiplied
        # by alpha so that transparent pixels do not bleed into the ink.
        ink = by_rows(lambda rows: color[rows] * (alpha[rows] / 255)[..., None], alpha.shape[0])
        planes = [Image.fromarray(alpha)] + [Image.fromarray(ink[..., ch]) for ch in range(3)]
        if k > 1:
            # Reduce the photo first, then resample between the reduced
            # photo and the reduced output: far fewer pixels to work out.
            planes = list(POOL.map(lambda plane: plane.reduce(k), planes))
            rx0, ry0, rx1, ry1 = rx0 // k, ry0 // k, -(-rx1 // k), -(-ry1 // k)
        a, b, c, d, e, f, g, hh = perspective(
            [(x / k, y / k) for x, y in corners(size)],
            [((x - box[0]) / k, (y - box[1]) / k) for x, y in quad],
        )

        def part(rows):
            # The map for output pixels counted from this strip's corner.
            ox, oy = rx0, ry0 + rows.start
            den = 1 + g * ox + hh * oy
            coeffs = tuple(
                v / den for v in (a, b, a * ox + b * oy + c, d, e, d * ox + e * oy + f, g, hh)
            )
            warp = lambda plane: np.asarray(
                plane.transform(
                    (rx1 - rx0, rows.stop - rows.start),
                    Image.Transform.PERSPECTIVE,
                    coeffs,
                    Image.Resampling.BICUBIC,
                )
            )
            wa = np.clip(warp(planes[0]), 0, 1)
            out = np.empty(wa.shape + (4,), np.uint8)
            for ch in range(3):
                out[..., ch] = (
                    np.clip(warp(planes[ch + 1]) / np.maximum(wa, 1e-6), 0, 1) * 255
                ).round()
            out[..., 3] = (wa * 255).round()
            return out

        return Image.fromarray(by_rows(part, ry1 - ry0))

    def render(
        self,
        settings,
        erase=(),
        lassos=(),
        keep=(),
        crop=None,
        quad=None,
        pen=(),
        view=None,
        areas=(),
        keep_areas=(),
        local=(),
    ):
        """The cleaned image: ink colour, alpha from darkness; RGBA, or RGB
        blended over white for a "white" background. The highlighted parts
        `local` have settings of their own (see Photo.local).

        Only what is inside the `keep_areas` or under the `keep` strokes (see
        keep_mask), if there are any, is left, and `areas` of it are moved
        (see move_areas). `crop` (x0,y0,x1,y1 in pixels of the original) keeps only that
        region. `quad` (four x,y photo points: the output's top-left,
        top-right, bottom-right and bottom-left corners) instead resamples
        the region it encloses into a rectangle; it takes precedence over
        `crop`. The `pen` strokes (see pen_layer) are drawn over the result.

        For the GUI, `view` (see view_region) asks for only the part that
        shows, no finer than the screen, and without the pen strokes (which
        the GUI draws itself; with them if its `pen` is set, as for an image
        that is added to another, where they only show). Returns the image, the part x0,y0,x1,y1 of
        the whole output that it shows, and the whole output's size (w, h).
        """
        if quad is not None and quad_box(quad):
            crop, quad = quad_box(quad), None
        if quad is None:
            h, w = self.shape
            crop = clamp_crop(crop, self.shape) or (0, 0, w, h)
            size = (crop[2] - crop[0], crop[3] - crop[1])
        else:
            size = quad_size(quad)
        region, k = view_region(view, size)
        masks = (settings, erase, lassos, keep, keep_areas, local)
        balance = self.balance(settings, erase, lassos, keep, crop, quad, keep_areas)
        if quad is None:
            box = tuple(v + crop[i % 2] for i, v in enumerate(region))
            alpha, color = self.ink(box, masks, balance, areas)

            def part(rows):
                out = np.empty(alpha[rows].shape + (4,), np.uint8)
                out[..., :3] = color[rows]
                out[..., 3] = (alpha[rows] * 255).round()
                return out

            image = Image.fromarray(by_rows(part, alpha.shape[0]))
            if k > 1:  # before the background: less to blend
                image = image.reduce(k)
        else:
            image = self.warped(quad, size, region, k, balance, masks, areas)
        image = on_background(image, settings["background"])
        if view is None and pen:
            image = draw_pen(image, pen, output_map(crop, quad, size))
        elif pen and view.get("pen"):
            # (As they show at that size: a stroke's width is in the output's pixels.)
            to = output_map(crop, quad, size)
            image = draw_pen(
                image,
                [
                    {
                        **s,
                        "width": s["width"] / k,
                        **({"feather": s["feather"] / k} if s.get("feather") else {}),
                    }
                    for s in pen
                ],
                lambda points: (to(points) - region[:2]) / k,
            )
        return image, region, size


# Image files -----------------------------------------------------------------
#
# Images are absolute paths (not resolving symlinks, so they print as the user
# knows them). An image's path is where its cleaned PNG goes once committed;
# before that it may be the photo itself (sketch.jpg, cleaned to sketch.png).


def originals_dir(path):
    """Directory that keeps the original and saved settings of image `path`."""
    return path.parent / ORIGINALS_DIR


def deleted_dir(path):
    """Directory that keeps what is left of image `path` if it was deleted
    while added to others (see keep_for_others)."""
    return originals_dir(path) / DELETED_DIR


def in_originals(path):
    """Whether `path` is an originals directory or inside one."""
    return ORIGINALS_DIR in path.parts


def shown(path):
    """`path` for messages and the GUI: relative to the current directory if
    inside it, else absolute."""
    rel = os.path.relpath(path)
    return str(path) if rel == ".." or rel.startswith(".." + os.sep) else rel


def find_original(path):
    """The original photo of image `path` in its originals directory, if any.

    Matched by name; for a PNG (which a cleaned image always is), whatever the
    extension: a cleaned sketch.png comes from .edit_image_originals/sketch.jpg.
    """

    def among(originals):
        if (originals / path.name).is_file():
            return originals / path.name
        if path.suffix.lower() != ".png":
            return None
        matches = sorted(
            p
            for p in originals.glob(glob.escape(path.stem) + ".*")
            if p.stem == path.stem and p.suffix.lower() in IMAGE_SUFFIXES and p.is_file()
        )
        return matches[0] if matches else None

    # (An image that was deleted, and is not there itself, may have its
    # original kept for the images it is added to.)
    return among(originals_dir(path)) or (None if path.exists() else among(deleted_dir(path)))


def resolve(arg):
    """Path of image file `arg` (the .png extension is optional), which must
    exist or have an original. Exits on a bad `arg`."""
    path = Path(os.path.abspath(arg))
    if in_originals(path):
        sys.exit(
            f"error: {arg} is in {ORIGINALS_DIR}/, which keeps the originals of "
            "edited images; edit the image itself instead"
        )
    if not path.exists() and not path.suffix:
        path = path.with_suffix(".png")
    if path.is_dir():
        sys.exit(f"error: {arg} is a directory")
    if not path.exists() and find_original(path) is None:
        sys.exit(f"error: no image {arg}")
    if path.suffix.lower() not in IMAGE_SUFFIXES:
        sys.exit(f"error: {arg} is not a {'/'.join(sorted(IMAGE_SUFFIXES))} image")
    return path


def images_in(directory):
    """The images in `directory` (not hidden ones), and those of which only
    the original is left (as the PNG it is cleaned to)."""
    return list(scan_images(directory))


def scan_images(directory):
    """The images of `directory` as images_in lists them, each with whether
    it has an original (as find_original would find one): a dict, in order.
    Empty if the directory cannot be read."""

    def image_names(d):
        try:
            return {
                p.name for p in d.iterdir() if p.suffix.lower() in IMAGE_SUFFIXES and p.is_file()
            }
        except OSError:
            return set()

    names = {n for n in image_names(directory) if not n.startswith(".")}
    stems = {Path(n).stem for n in names}
    kept = image_names(directory / ORIGINALS_DIR)
    kept_stems = {Path(n).stem for n in kept}
    for n in kept:
        if Path(n).stem not in stems:
            names.add(Path(n).stem + ".png")
            stems.add(Path(n).stem)
    cleaned = lambda n: n in kept or (n.lower().endswith(".png") and Path(n).stem in kept_stems)
    return {directory / n: cleaned(n) for n in sorted(names, key=lambda n: (n.lower(), n))}


def figure_dates(path, cleaned):
    """When image `path` was `modified` and `added`, in seconds since 1970,
    and its `size` in bytes, for the GUI to sort by. Modified is when its
    file last changed: for a `cleaned` one, when it was last committed. Added
    is when the photo itself is from: the same, or for a cleaned one when its
    original last changed (which a commit leaves as it was). Zeros for what
    cannot be read."""

    def stat(p):
        try:
            return p.stat() if p else None
        except OSError:
            return None

    original = stat(find_original(path)) if cleaned else None
    now = stat(path) or original
    first = original or now
    return {
        "modified": now.st_mtime if now else 0,
        "added": first.st_mtime if first else 0,
        "size": now.st_size if now else 0,
    }


def source_of(path):
    """The photo to clean for image `path`: its original if already moved."""
    return find_original(path) or path


def commit(
    path,
    image,
    settings,
    erase,
    crop,
    gui=None,
    quad=None,
    lassos=(),
    keep=(),
    pen=(),
    areas=(),
    keep_areas=(),
    highlights=(),
    local=(),
    links=(),
):
    """Write cleaned `image` for image `path`, moving the original aside, and
    save the settings, erase boxes and lassos, keep areas (and strokes),
    highlight strokes (and the highlighted parts `local`, with their own
    settings), pen strokes, moved areas, added images (`links`: each a dict
    of its `path` and `matrix`), and crop box or quad it was made
    with (with a quad, `crop` is the box around
    it).

    Returns a one-line description of what happened.
    """
    check_can_save(path)
    original = find_original(path)
    recleaning = original is not None
    # The output is PNG, to keep transparency.
    target = path.with_suffix(".png")
    if not recleaning:
        original = originals_dir(path) / path.name
        if target != path and target.exists():
            raise ValueError(
                f"{shown(path)} would be saved as {shown(target)}, which is "
                "another image; rename one of them first"
            )
    tmp = target.with_name(target.name + ".tmp")
    image.save(tmp, format="PNG", optimize=True)
    # The pasted images are kept next to the image from now on.
    for k in areas:
        kept = originals_dir(path) / PASTED_DIR / k["paste"] if "paste" in k else None
        if kept and not kept.exists() and k.get("image") and Path(k["image"]).is_file():
            kept.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(k["image"], kept.with_name(kept.name + ".tmp"))
            kept.with_name(kept.name + ".tmp").replace(kept)
    if not recleaning:
        original.parent.mkdir(parents=True, exist_ok=True)
        shutil.move(path, original)
    tmp.replace(target)
    save_state(
        path,
        settings,
        erase,
        crop,
        gui,
        quad,
        lassos,
        keep,
        pen,
        areas,
        keep_areas,
        highlights,
        local,
        links,
    )

    what = "Cleaned again from the original" if recleaning else "Original moved to"
    return f"Saved new {shown(target)}. {what} {shown(original)}."


def version_path(path, name):
    """Where another version of image `path` called `name` goes ("Save As"):
    a PNG next to it (an image extension in `name` is left out). ValueError
    if that is no name for one, or the name of an image that is there."""
    name = name.strip()
    if Path(name).suffix.lower() in IMAGE_SUFFIXES:
        name = Path(name).stem
    if not name or name.startswith(".") or any(c in name for c in ("/", os.sep, "\0")):
        raise ValueError("an image's name is not empty, has no / and does not start with a dot")
    target = path.parent / (name + ".png")
    taken = any(p.stem == name for p in scan_images(path.parent))
    if taken or target.exists() or saved_path(target).exists():
        raise ValueError(f"there is an image {shown(target)} already")
    return target


def start_version(path, target):
    """Make image `target` (see version_path) one that is cleaned from the
    same photo as image `path`: a copy of that photo is its original, with a
    copy of what `path` was last committed with (so that what this version
    does not know of it is kept), for commit to go on from. Returns the files
    made, to remove if nothing comes of it."""
    check_can_save(path)
    src = source_of(path)
    made = [originals_dir(target) / (target.stem + src.suffix)]
    made[0].parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(src, made[0])  # (with its date: the photo is as old)
    if saved_path(path).exists():
        made.append(saved_path(target))
        shutil.copyfile(saved_path(path), made[1])
    return made


def image_files(path):
    """The files that image `path` is: itself, its original and what it was
    committed with, as far as they are there."""
    files = [path, find_original(path), saved_path(path)]
    return list(dict.fromkeys(f for f in files if f and f.is_file()))


def added_images(directories, but=None):
    """The images that are added to others, going by what the images of
    `directories` were last committed with (not image `but`): their paths,
    each without its extension (a photo and its cleaned PNG are one image)."""
    found = set()
    for d in directories:
        for f in sorted((d / ORIGINALS_DIR).glob("*.json")):
            owner = d / (f.stem + ".png")
            if but is not None and owner.with_suffix("") == but.with_suffix(""):
                continue
            try:
                links = json.loads(f.read_text()).get("linked_images")
            except (OSError, ValueError, AttributeError):
                continue
            for k in map(as_link, links if isinstance(links, list) else []):
                if k:
                    found.add(link_path(owner, k["name"]).with_suffix(""))
    return found


def keep_for_others(path):
    """Image `path` is deleted, but is added to other images: its photo and
    what it was committed with move to a directory of their own in the
    originals directory, where the images it is added to still find them
    (see find_original and saved_path) and nothing lists it as an image.
    Returns the files that were moved."""
    keep = [f for f in (source_of(path), saved_path(path)) if f.is_file()]
    deleted_dir(path).mkdir(parents=True, exist_ok=True)
    for f in keep:
        shutil.move(f, deleted_dir(path) / f.name)
    return keep


def trash(files):
    """Move `files` to the desktop's trash. ValueError if that cannot be
    done: nothing is deleted for good instead."""
    left = [str(f) for f in files]
    said = "there is no gio or kioclient to do it with"
    for tool in ("gio", "kioclient"):
        if not left:
            break
        if not shutil.which(tool):
            continue
        command = (
            [tool, "trash", "--", *left] if tool == "gio" else [tool, "move", *left, "trash:/"]
        )
        try:
            done = subprocess.run(command, capture_output=True, text=True)
        except OSError as e:
            said = str(e)
            continue
        left = [f for f in left if os.path.lexists(f)]
        if left:
            said = done.stderr.strip() or f"{tool} failed"
    if left:
        raise ValueError(f"could not move to the trash: {said}")


# Saved settings --------------------------------------------------------------
#
# Each commit saves what the cleaned image was made with in
# .edit_image_originals/<name>.json next to it (<name> without the
# extension). Another version of an image ("Save As", see start_version) is
# an image like any other: it has a copy of the photo as its original and a
# file of its own, which starts as a copy of the first one's (unknown fields
# and all). The file of an image that was deleted while it was added to
# others is kept, with its photo, in .edit_image_originals/deleted/, for
# those to go on showing it (see keep_for_others). E.g.
#
#   {"format": 1, "written_by": "edit_image",
#    "committed": "2026-10-31T16:20:00+01:00",
#    "settings": {"paper_px": 400, "core": 0.4, "floor": 0.12, "edge_px": 1,
#                 "min_area": 1, "fill_px": 0, "saturation": 1.0, "black": 1.0,
#                 "background": "white"},
#    "erase": [[720, 810, 760, 841]],
#    "erase_lassos": [[[10, 10], [60, 12], [30, 50]]],
#    "keep_areas": [[[80, 300], [900, 300], [900, 700], [80, 700]]],
#    "keep_strokes": [{"width": 80, "points": [[300, 400], [900, 420]]},
#                     {"width": 40, "points": [[600, 410]], "erase": true}],
#    "highlight_strokes": [{"width": 60, "points": [[500, 200], [700, 240]]}],
#    "highlight_areas": [{"strokes": [{"width": 60, "points": [[500, 200], [700, 240]]}],
#                         "floor": 0.15, "core": 0.36, "min_area": 5}],
#    "pen_strokes": [{"width": 6, "color": "#d03b3b", "points": [[300, 400], [900, 420]]},
#                    {"width": 20, "points": [[600, 410]], "erase": true}],
#    "move_areas": [{"points": [[100, 100], [400, 100], [400, 300], [100, 300]],
#                    "matrix": [1, 0, 250, 0, 1, -40]},
#                   {"points": [[500, 80], [560, 80], [530, 130]], "erase": true}],
#    "linked_images": [{"name": "other.png", "matrix": [1, 0, 2100, 0, 1, 50]}],
#    "pasted_images": [{"file": "0f3a9c2b7d1e4f5a6b7c8d9e.png", "size": [640, 480],
#                       "matrix": [0.5, 0, 300, 0, 0.5, 900], "after": 1}],
#    "crop": [90, 50, 1900, 1400],
#    "crop_quad": {"corners": [[100, 50], [1900, 80], [1880, 1400], [90, 1390]],
#                  "crop": [90, 50, 1900, 1400]},
#    "gui": {"min_area_window": [1, 2000], "crop_angle": 0}}
#
# Settings added later have a `saved_default` for files without them:
# paper_px 72, fill_px 0, black 0 and background "transparent" reproduce the
# images made before they existed. A setting whose default changed since (core was
# 0.55, min_area 120, edge_px 3) has its first default as `saved_default`. Settings are
# numbers, except those with `choices` (background), which are one of these
# strings.
# Boxes are x0,y0,x1,y1 in pixels of the original photo; lassos are polygons
# of x,y points. "keep_strokes" (added later; none, as in files without
# them, keeps the whole photo) are brush strokes, in the order they were
# made: each the brush width and the points of its centre line in photo
# pixels; one with "erase" true is of the eraser, and takes away from those
# before it (see keep_mask). Only what is under them is kept. They were
# painted with the Highlight tool when that still cut away what was not
# highlighted; the GUI now only shows them, to remove. "keep_areas" (added
# after the moved areas) are polygons of x,y points, of the Keep tool: with
# any, only what is inside them (or under the keep strokes) is kept, less
# the erase areas. "highlight_strokes" (added with them) are brush strokes
# like the keep strokes, of the Highlight tool as it is now: the parts that
# the user wants to come out better; the image does not depend on them.
# "highlight_areas" (added after them) are the highlighted parts that have
# settings of their own: each the strokes that make it up (some of the
# highlight strokes, which touch) and the floor, core and min_area that hold
# under them, blended into the rest of the image around their edge (see
# Photo.local). Highlight strokes that are in none of them change nothing.
# A stroke of these, or of the pen, can have a "feather" (added later): how
# far it fades out, as the sigma of a Gaussian in pixels (a highlight's
# around where it was painted, where it counts fully, see feathered; a
# pen's to either side of its edge); one without it fades as all did before
# (a highlight's to either side of its edge, over FEATHER of the brush
# width; a pen's not at all). A version that does not know it shows
# such a stroke that way, and writes it without: so the feathers of the pen
# strokes are also in "pen_feathers" (see there), which such a version
# keeps, and from which the strokes that are still there after it get
# theirs back. A highlight stroke, and
# the part it is in, can have "subtract": true (added with it): a part with
# nothing to show, only specks. Its floor, core and min_area are those with
# which nothing shows there (see clear_settings), so every version makes
# the same image of it; "subtract" only says what the part is for, to the
# GUI (which works its settings out again when its strokes change).
# "linked_images" (added after those) are other images that are added to
# this one: each the image's file, as a path from this image's directory (a
# photo that has become a PNG since is found as that), and the matrix that
# takes a pixel of its cleaned image to a photo point of this one (see
# compose; with a perspective crop the image keeps its shape, see
# link_corners: versions before that bent it along with the photo). They are cleaned by their own
# saved settings, not by anything kept here. A version that does not know them commits the image
# without them and leaves them in the file. A version that does not know one of these four commits
# the image without it (so, for the first two, with more of the photo) and leaves them in the file.
# Pen strokes (added later still; see pen_layer) are drawn over the cleaned image and are like the
# keep strokes, with the pen's colour as "#rrggbb" (an eraser stroke has none); a version that does
# not know them commits the image without them and leaves them in the file. Moved areas
# (added after those; see move_areas) are in the order they were made: each
# the points around it in photo pixels and the "matrix" [a, b, c, d, e, f]
# that takes a photo point x,y of it to a x + b y + c, d x + e y + f. One with
# "copy" true leaves the ink where it was, too. One with
# "erase" true has no matrix: it blanks its area out of the image as the
# areas before it left it (an erase area drawn on the cleaned image after
# something was moved; those drawn before are in "erase_lassos"). A version
# that does not know them commits the image without them and leaves them in
# the file. "pasted_images" (added after the added images) are pictures
# that were pasted or dropped into the image, which go into it as they are,
# uncleaned (see move_areas): each its "file" (a PNG named by what is in it,
# in .edit_image_originals/pasted/ next to the image; one that is not there
# is left out of the image and stays in the list), the "size" (w, h) of
# that picture, the "matrix" that takes a pixel of it to a photo point, and
# "after": how many of the moved areas are done before it is put down (more
# than there are: after them all), so that those made since move and erase
# it too. A version that does not know them commits the image without them
# and leaves them in the file; if it changed the moved areas, "after" still
# counts them as they are then. A crop quad (added after "crop") lists the photo positions
# of the output's top-left, top-right, bottom-right and bottom-left corners.
# Versions that know quads write the box around it as "crop", for versions
# that do not, and repeat that box inside "crop_quad": if the two differ, an
# older version changed the crop since, so the quad is stale and ignored.
# "gui" holds view state that only the GUI uses (crop_angle: how far the
# output is the photo turned, clockwise, in degrees); the image does not depend on
# it.
#
# (This script was edit_image before it was gui scan_image: the directory and
# "written_by" keep that name, as older versions and the files there do.
# Before that it was scripts/process_drawing.py in one repo and kept these
# files in its figures/originals/. Only the directory changed: the files
# themselves are the same.)
#
# These files must stay readable by both older and newer versions of this
# script. So:
#   - Readers ignore fields and settings they do not know, and use defaults
#     for missing or invalid ones (out-of-range values are clamped), never
#     failing because of the file.
#   - Writers keep the fields and settings of an existing file that they do
#     not know, so an older version does not drop what a newer one saved.
#   - A setting or field keeps its name and meaning forever. To change
#     either, add a new name. A new setting that changes the image gets a
#     `saved_default` in SETTINGS reproducing the old behaviour.
#   - A new field that supersedes an old one (like crop_quad over crop) is
#     written together with the old field's best approximation, and records
#     that approximation so that a later change by an older version, which
#     only updates the old field, can be detected.
#   - Bump SAVED_FORMAT only if no compatible change is possible. A reader
#     seeing a newer format warns and still loads what it understands, but
#     refuses to commit over it (it could not keep it consistent).
SAVED_FORMAT = 1


def saved_path(path):
    """Saved settings file of image `path` (of one that was deleted while
    added to others: where that is kept, see keep_for_others)."""
    usual = originals_dir(path) / (path.stem + ".json")
    kept = deleted_dir(path) / usual.name
    return kept if not usual.exists() and not path.exists() and kept.exists() else usual


def load_saved(path):
    """The saved settings record of image `path` as a dict, or None."""
    f = saved_path(path)
    if not f.exists():
        return None
    try:
        data = json.loads(f.read_text())
        if not isinstance(data, dict):
            raise ValueError("not a JSON object")
    except (OSError, ValueError) as e:
        print(f"warning: ignoring {shown(f)}: {e}", file=sys.stderr)
        return None
    fmt = data.get("format")
    if isinstance(fmt, int) and fmt > SAVED_FORMAT:
        print(
            f"warning: {shown(f)} is from a newer version of this "
            "script; using the parts this version understands",
            file=sys.stderr,
        )
    return data


def check_can_save(path):
    """Raise ValueError if image `path`'s saved record is from a newer
    format, which this version must not overwrite."""
    data = load_saved(path)
    fmt = data.get("format") if data else None
    if isinstance(fmt, int) and fmt > SAVED_FORMAT:
        raise ValueError(
            f"{shown(saved_path(path))} was saved by a newer "
            "version of this script; commit with that version"
        )


def clamp_setting(key, value):
    """`value` as setting `key`'s type, clipped to its range. Raises
    ValueError for a value that is not one of the setting's `choices`."""
    spec = SETTINGS[key]
    if "choices" in spec:
        if value not in spec["choices"]:
            raise ValueError(f"{key} must be one of {', '.join(spec['choices'])}")
        return value
    value = spec["type"](value)
    if isinstance(value, float) and not math.isfinite(
        value
    ):  # (NaN would pass the clipping as it is)
        raise ValueError(f"{key} must be a number")
    value = max(value, spec["min"])
    return value if spec.get("open_max") else min(value, spec["max"])


def as_box(value):
    """`value` as an x0,y0,x1,y1 box of ints, or None if it is not one."""
    try:
        b = tuple(int(v) for v in value)
    except (TypeError, ValueError, OverflowError):  # (overflow: an infinite or huge number)
        return None
    return b if len(b) == 4 else None


def as_points(value, n_min, n_max=None):
    """`value` as a list of [x, y] float points (n_min to n_max of them), or
    None if it is not one."""
    try:
        pts = [[float(x), float(y)] for x, y in value]
    except (TypeError, ValueError, OverflowError):
        return None
    ok = (
        len(pts) >= n_min
        and (n_max is None or len(pts) <= n_max)
        and all(np.isfinite(v) for p in pts for v in p)
    )
    return pts if ok else None


def as_stroke(value):
    """`value` as a highlight stroke (a dict with `width`, `points` and
    `erase`, see keep_mask; and, if it has them, its `feather` and
    `subtract`, see Photo.local), or None if it is not one."""
    if not isinstance(value, dict):
        return None
    pts = as_points(value.get("points"), 1)
    try:
        width = float(value.get("width"))
    except (TypeError, ValueError, OverflowError):
        return None
    if not pts or not np.isfinite(width) or width <= 0:
        return None
    stroke = {"width": width, "points": pts, "erase": value.get("erase") is True}
    # What was added later is there only if it is set (see stroke_feather).
    feather = value.get("feather")
    if (
        isinstance(feather, (int, float))
        and not isinstance(feather, bool)
        and np.isfinite(feather)
        and feather >= 0
    ):
        stroke["feather"] = min(float(feather), 2000.0)
    if value.get("subtract") is True and not stroke["erase"]:
        stroke["subtract"] = True
    return stroke


def stroke_sign(stroke):
    """What tells a stroke from the others, whatever else it has: its width,
    whether it is of the eraser, and where it starts and ends."""
    first, last = stroke["points"][0], stroke["points"][-1]
    return (
        round(stroke["width"], 3),
        stroke["erase"],
        len(stroke["points"]),
        *(round(v, 3) for v in (*first, *last)),
    )


def pen_feathers(pen):
    """The feathers of pen strokes `pen`, as saved next to them: for each
    stroke that has one, the `feather` and the stroke it is `of` (its width,
    whether it is of the eraser, and its first and last points). A version
    that does not know a stroke's feather leaves it out when it writes the
    strokes again, but keeps this, by which the strokes that are still there
    then get theirs back (see saved_state)."""
    return [
        {
            "feather": json_number(k["feather"]),
            "of": {
                "width": json_number(k["width"]),
                "erase": bool(k.get("erase")),
                "points": [[json_number(v) for v in p] for p in k["points"]],
            },
        }
        for k in pen
        if "feather" in k
    ]


def as_local(value):
    """`value` as a highlighted part with settings of its own (a dict of
    `strokes`, at least one of them of the brush, and floor, core and
    min_area; see Photo.local), or None if it is not one."""
    if not isinstance(value, dict) or not isinstance(value.get("strokes"), list):
        return None
    strokes = [k for k in map(as_stroke, value["strokes"]) if k]
    try:
        own = {key: clamp_setting(key, value[key]) for key in LOCAL_SETTINGS}
    except (KeyError, TypeError, ValueError, OverflowError):
        return None
    if not any(not k["erase"] for k in strokes) or not all(np.isfinite(v) for v in own.values()):
        return None
    return {
        "strokes": strokes,
        **own,
        **({"subtract": True} if value.get("subtract") is True else {}),
    }


def as_link(value):
    """`value` as an added image (a dict with its `name` and the `matrix`
    that puts it down; see compose), or None if it is not one."""
    if not isinstance(value, dict) or not isinstance(value.get("name"), str) or not value["name"]:
        return None
    matrix = as_area({"points": [[0, 0], [1, 0], [0, 1]], "matrix": value.get("matrix")})
    return matrix and {"name": value["name"], "matrix": matrix["matrix"]}


def as_pen(value):
    """`value` as a pen stroke (a highlight stroke that also has a `color`,
    "#rrggbb", unless it is of the eraser; see pen_layer), or None if it is
    not one."""
    stroke = as_stroke(value)
    if not stroke or stroke["erase"]:
        return stroke
    color = value.get("color")
    if not (isinstance(color, str) and re.fullmatch(r"#[0-9a-fA-F]{6}", color)):
        return None
    return {**stroke, "color": color.lower()}


def as_area(value):
    """`value` as a moved area (a dict with the `points` around it and its
    `matrix`, and `copy` set for a copy; or `erase` set instead; see
    move_areas), or None if it is not one."""
    if not isinstance(value, dict):
        return None
    pts = as_points(value.get("points"), 3)
    if not pts:
        return None
    if value.get("erase") is True:
        return {"points": pts, "erase": True}
    copy = {"copy": True} if value.get("copy") is True else {}
    try:
        matrix = [float(v) for v in value.get("matrix")]
    except (TypeError, ValueError, OverflowError):
        return None
    if len(matrix) != 6 or not all(np.isfinite(v) for v in matrix):
        return None
    a, b, _, d, e, _ = matrix
    if abs(a * e - b * d) < 1e-9:  # it squashes the area flat
        return None
    return {"points": pts, "matrix": matrix, **copy}


def saved_state(path):
    """Settings, erase boxes and lassos, keep areas and strokes, highlight
    and pen strokes, moved areas, crop box or quad and GUI state saved for image `path`, made valid
    for this version, or
    None if nothing is saved."""
    data = load_saved(path)
    if data is None:
        return None
    raw = data.get("settings")
    raw = raw if isinstance(raw, dict) else {}
    settings = {}
    for key, spec in SETTINGS.items():
        try:
            settings[key] = clamp_setting(key, raw[key])
        except (KeyError, TypeError, ValueError, OverflowError):
            settings[key] = spec.get("saved_default", spec["default"])
    erase = data.get("erase")
    erase = [b for b in map(as_box, erase if isinstance(erase, list) else []) if b]
    lassos = data.get("erase_lassos")
    lassos = [
        p for p in (as_points(v, 3) for v in (lassos if isinstance(lassos, list) else [])) if p
    ]
    keep = data.get("keep_strokes")
    keep = [k for k in map(as_stroke, keep if isinstance(keep, list) else []) if k]
    keep_areas = data.get("keep_areas")
    keep_areas = [
        p
        for p in (as_points(v, 3) for v in (keep_areas if isinstance(keep_areas, list) else []))
        if p
    ]
    marks = data.get("highlight_strokes")
    marks = [k for k in map(as_stroke, marks if isinstance(marks, list) else []) if k]
    local = data.get("highlight_areas")
    local = [k for k in map(as_local, local if isinstance(local, list) else []) if k]
    pen = data.get("pen_strokes")
    pen = [k for k in map(as_pen, pen if isinstance(pen, list) else []) if k]
    # The feathers that a version that did not know them left out when it
    # wrote the strokes again (see pen_feathers).
    lost = {}
    for entry in data.get("pen_feathers") if isinstance(data.get("pen_feathers"), list) else []:
        if isinstance(entry, dict) and (
            k := as_stroke(
                {**entry.get("of", {}), "feather": entry.get("feather")}
                if isinstance(entry.get("of"), dict)
                else None
            )
        ):
            lost[stroke_sign(k)] = k.get("feather")
    for k in pen:
        if "feather" not in k and lost.get(stroke_sign(k)) is not None:
            k["feather"] = lost[stroke_sign(k)]
    areas = data.get("move_areas")
    areas = [k for k in map(as_area, areas if isinstance(areas, list) else []) if k]
    pastes = data.get("pasted_images")
    pastes = [k for k in map(as_paste, pastes if isinstance(pastes, list) else []) if k]
    links = data.get("linked_images")
    links = [
        {**k, "name": shown(link_path(path, k["name"]))}
        for k in map(as_link, links if isinstance(links, list) else [])
        if k
    ]
    crop = as_box(data.get("crop"))
    quad = data.get("crop_quad")
    quad = (
        as_points(quad.get("corners"), 4, 4)
        if isinstance(quad, dict) and crop and as_box(quad.get("crop")) == crop
        else None
    )
    gui = data.get("gui")
    return {
        "settings": settings,
        "erase": erase,
        "erase_lassos": lassos,
        "keep_strokes": keep,
        "keep_areas": keep_areas,
        "highlight_strokes": marks,
        "highlight_areas": local,
        "pen_strokes": pen,
        "move_areas": areas,
        "pasted_images": pastes,
        "linked_images": links,
        "crop": crop,
        "crop_quad": quad,
        "gui": gui if isinstance(gui, dict) else {},
        "committed": data.get("committed"),
    }


def json_number(v):
    """`v` rounded to 0.01, as an int if whole."""
    v = round(float(v), 2)
    return int(v) if v.is_integer() else v


def save_state(
    path,
    settings,
    erase,
    crop,
    gui=None,
    quad=None,
    lassos=(),
    keep=(),
    pen=(),
    areas=(),
    keep_areas=(),
    highlights=(),
    local=(),
    links=(),
):
    """Save what image `path` was committed with, keeping fields of an
    existing record that this version does not know. With a crop `quad`,
    `crop` is the box around it. The pasted images are among `areas` (see
    with_pastes)."""
    old = load_saved(path) or {}
    areas, pastes = without_pastes(areas)
    data = {"format": SAVED_FORMAT}  # first in the file
    data.update((k, v) for k, v in old.items() if k != "format")
    data["written_by"] = "edit_image"
    data["committed"] = datetime.datetime.now().astimezone().isoformat(timespec="seconds")
    old_settings = old.get("settings")
    data["settings"] = {**(old_settings if isinstance(old_settings, dict) else {}), **settings}
    data["erase"] = [list(b) for b in erase]
    data["erase_lassos"] = [[[json_number(v) for v in p] for p in pts] for pts in lassos]
    stroke = lambda k: {
        "width": json_number(k["width"]),
        **({} if k.get("erase") or "color" not in k else {"color": k["color"]}),
        "points": [[json_number(v) for v in p] for p in k["points"]],
        **({"erase": True} if k.get("erase") else {}),
        **({"feather": json_number(k["feather"])} if "feather" in k else {}),
        **({"subtract": True} if k.get("subtract") else {}),
    }
    data["keep_strokes"] = [stroke(k) for k in keep]
    data["keep_areas"] = [[[json_number(v) for v in p] for p in pts] for pts in keep_areas]
    data["highlight_strokes"] = [stroke(k) for k in highlights]
    data["highlight_areas"] = [
        {
            "strokes": [stroke(k) for k in part["strokes"]],
            **{key: json_number(part[key]) for key in LOCAL_SETTINGS},
            **({"subtract": True} if part.get("subtract") else {}),
        }
        for part in local
    ]
    data["pen_strokes"] = [stroke(k) for k in pen]
    data["pen_feathers"] = pen_feathers(pen)
    if not data["pen_feathers"]:
        del data["pen_feathers"]
    six = lambda v: int(v) if (v := round(float(v), 6)).is_integer() else v
    data["linked_images"] = [
        {"name": os.path.relpath(k["path"], path.parent), "matrix": [six(v) for v in k["matrix"]]}
        for k in links
    ]
    data["pasted_images"] = [
        {
            "file": k["file"],
            "size": k["size"],
            "matrix": [six(v) for v in k["matrix"]],
            "after": k["after"],
        }
        for k in pastes
    ]
    if not pastes and "pasted_images" not in old:
        del data["pasted_images"]
    data["move_areas"] = [
        {
            "points": [[json_number(v) for v in p] for p in k["points"]],
            **(
                {"erase": True}
                if k.get("erase")
                else {
                    "matrix": [
                        (lambda v: int(v) if v.is_integer() else v)(round(float(v), 6))
                        for v in k["matrix"]
                    ],
                    **({"copy": True} if k.get("copy") else {}),
                }
            ),
        }
        for k in areas
    ]
    data["crop"] = list(crop) if crop else None
    if quad is not None:
        data["crop_quad"] = {
            "corners": [[json_number(v) for v in p] for p in quad],
            "crop": list(crop),
        }
    else:
        data.pop("crop_quad", None)
    if gui:
        old_gui = old.get("gui")
        data["gui"] = {**(old_gui if isinstance(old_gui, dict) else {}), **gui}
    text = json.dumps(data, indent=2)
    # Keep plain number lists such as boxes on one line.
    one_line = lambda m: "[" + ", ".join(v.strip() for v in m.group(1).split(",\n")) + "]"
    text = re.sub(r"\[\s+([-\d.eE+]+(?:,\s+[-\d.eE+]+)*)\s+\]", one_line, text)
    # ... and lists of such lists (points of a lasso or quad) too.
    text = re.sub(r"\[\s+(\[[^\[\]\n]*\](?:,\s+\[[^\[\]\n]*\])*)\s+\]", one_line, text)
    f = saved_path(path)
    tmp = f.with_name(f.name + ".tmp")
    tmp.write_text(text + "\n")
    tmp.replace(f)


# Web GUI ---------------------------------------------------------------------


class Session:
    """State shared by the GUI's requests: the directories it shows the
    images of, the images (by name, as the GUI shows them) and the photos
    opened last, flattened, with the steps of cleaning them."""

    CACHED = 4  # flattened photos kept, the most recently used

    def __init__(self, dirs, start=None, remember=None):
        self.dirs = list(dirs)
        self.remember = remember  # the file to note the directories in, see SHOWN_FILE
        self.noted()
        self.cache = {}  # name -> (source path, mtime, paper_px, Photo)
        self.lock = threading.Lock()
        self.opening = threading.Lock()  # held while a photo is flattened
        self.paths = {}  # every image listed so far, also those gone since
        self.figures()
        self.start = shown(start) if start and shown(start) in self.paths else None

    def path(self, name):
        """The image called `name`. KeyError for one that is not offered: not
        listed, nor one that was deleted and is kept for the images it is
        added to (see keep_for_others)."""
        try:
            return self.paths[name]
        except KeyError:
            path = Path(os.path.abspath(name))
            ours = any(path.parent == Path(os.path.abspath(d)) for d in self.dirs)
            if not ours or path.exists() or find_original(path) is None:
                raise
            with self.lock:
                self.paths[name] = path
            return path

    def photo(self, name, paper_px):
        src = source_of(self.path(name))
        key = (src, src.stat().st_mtime, paper_px)

        def kept():
            with self.lock:
                hit = self.cache.pop(name, None)
                if hit and hit[:3] == key:
                    self.cache[name] = hit  # now the most recent
                    return hit[3]
                if hit:
                    self.cache[name] = hit

        photo = kept()  # (one that is kept does not wait for another's flattening)
        if photo:
            return photo
        # One request flattens the photo; the others asking for it wait.
        with self.opening:
            photo = kept()
            if photo:
                return photo
            photo = Photo(flatten(src, paper_px))
            with self.lock:
                self.cache.pop(name, None)
                self.cache[name] = (*key, photo)
                while len(self.cache) > self.CACHED:
                    del self.cache[next(iter(self.cache))]
                # Only the photo being edited keeps the steps of cleaning it.
                for other in list(self.cache.values())[:-1]:
                    other[3].forget()
        return photo

    def figures(self):
        """The images in the directories now, by name, each with what the GUI
        sorts them by (see figure_dates)."""
        found = {}
        for d in self.dirs:
            for p, cleaned in scan_images(d).items():
                found.setdefault(shown(p), (p, cleaned))
        with self.lock:
            self.paths.update((n, p) for n, (p, _) in found.items())
        return [
            {"name": n, "cleaned": cleaned, **figure_dates(p, cleaned)}
            for n, (p, cleaned) in found.items()
        ]

    def delete(self, name, linked=()):
        """Move image `name` to the trash, with its original and what it was
        committed with. If it is added to other images (as they were last
        committed, or as the page has them: the names `linked` of all that
        are added to any there), they go on showing it: its photo and what it
        was committed with are kept for them, out of sight (see
        keep_for_others). What was kept so for images that have all gone
        since, or have it no more, goes to the trash too. Returns the images
        that are left (see figures) and whether the image was kept so."""
        path = self.path(name)
        files = image_files(path)
        if not files or (not path.exists() and deleted_dir(path) in files[0].parents):
            raise ValueError(f"{shown(path)} is gone already")
        dirs = list(dict.fromkeys(Path(os.path.abspath(d)) for d in self.dirs))
        used = added_images(dirs, but=path)
        for other in linked:
            try:
                used.add(self.path(other).with_suffix(""))
            except KeyError:
                pass
        kept = path.with_suffix("") in used
        if kept:
            moved = keep_for_others(path)
            files = [f for f in files if f not in moved]
        stale = [
            f
            for d in dirs
            if (d / ORIGINALS_DIR / DELETED_DIR).is_dir()
            for f in (d / ORIGINALS_DIR / DELETED_DIR).iterdir()
            if f.is_file() and d / f.stem not in used
        ]
        trash(files + stale)
        with self.lock:
            self.cache.pop(name, None)
        return self.figures(), kept

    def noted(self):
        """Note the directories in the file that remembers them, if there is one."""
        if not self.remember:
            return
        try:
            self.remember.parent.mkdir(parents=True, exist_ok=True)
            new = self.remember.with_name(self.remember.name + ".new")
            new.write_text(json.dumps({"dirs": [str(Path(d).resolve()) for d in self.dirs]}) + "\n")
            new.replace(self.remember)
        except OSError:
            pass  # then the next start shows the ones noted before

    def show(self, dirs, start=None):
        """Show the images of the directories `dirs` instead, starting on image `start` if it
        is among them: what `gui scan_image PATH...` asks of the server that runs already.
        ValueError if one is not a directory."""
        dirs = [Path(d) for d in dirs]
        for d in dirs:
            if not d.is_absolute() or not d.is_dir():
                raise ValueError(f"{d} is not a directory")
            if in_originals(d):
                raise ValueError(f"{d} keeps the originals of edited images")
        self.dirs = dirs or self.dirs
        self.figures()
        self.start = shown(start) if start and shown(start) in self.paths else None
        self.noted()

    def shown_dirs(self):
        """The directories, as the GUI names them (~ for the home)."""
        home = str(Path.home())
        names = [str(Path(d).resolve()) for d in self.dirs]
        return [
            "~" + n[len(home) :] if n == home or n.startswith(home + os.sep) else n for n in names
        ]

    def change_dir(self, directory):
        """Show the images of `directory` instead. ValueError if it is not a
        directory or has no images: the GUI always has an image open."""
        directory = Path(directory).expanduser()
        if not directory.is_dir():
            raise ValueError(f"{directory} is not a directory")
        if not scan_images(directory):
            raise ValueError(f"There are no images in {directory}")
        self.dirs, self.start = [directory], None
        self.noted()
        return self.figures()

    def open_image(self, image):
        """Show the images of the directory that `image` is in instead (a
        path, or the name of an image that was listed before). Returns them
        (see change_dir) and the name of that image among them, or None if
        it is not: gone since. ValueError if it is no image to open."""
        path = self.paths.get(image) or Path(os.path.abspath(Path(image).expanduser()))
        if in_originals(path):
            raise ValueError(
                f"{path} is the original of an edited image; open the image "
                f"itself, in the directory that {ORIGINALS_DIR}/ is in"
            )
        if path.is_dir():
            return self.change_dir(path), None
        if path.suffix.lower() not in IMAGE_SUFFIXES:
            raise ValueError(f"{path} is not a {'/'.join(sorted(IMAGE_SUFFIXES))} image")
        figures = self.change_dir(path.parent)
        names = {f["name"] for f in figures}
        # (A photo that was cleaned since is listed as its PNG.)
        return figures, next(
            (n for n in (shown(path), shown(path.with_suffix(".png"))) if n in names), None
        )


def choose_directory(start):
    """Ask for a directory with the desktop's own dialog, starting in
    `start`: its path, "" if the dialog was closed without one, None if
    there is no dialog to ask with (the GUI then asks for the path)."""
    for command in (
        [
            "kdialog",
            "--title",
            "Image Scanner: directory of images",
            "--getexistingdirectory",
            str(start),
        ],
        [
            "zenity",
            "--file-selection",
            "--directory",
            "--title",
            "Image Scanner: directory of images",
            "--filename",
            str(start) + os.sep,
        ],
    ):
        if shutil.which(command[0]):
            try:
                done = subprocess.run(command, capture_output=True, text=True)
            except OSError:
                continue
            return done.stdout.strip() if done.returncode == 0 else ""
    return None


def choose_image(start):
    """Ask for an image with the desktop's own dialog, starting in `start`
    (see choose_directory)."""
    globs = " ".join("*" + e for e in sorted(IMAGE_SUFFIXES))
    for command in (
        [
            "kdialog",
            "--title",
            "Image Scanner: image to open",
            "--getopenfilename",
            str(start),
            f"Images ({globs})",
        ],
        [
            "zenity",
            "--file-selection",
            "--title",
            "Image Scanner: image to open",
            "--filename",
            str(start) + os.sep,
            "--file-filter",
            f"Images | {globs}",
        ],
    ):
        if shutil.which(command[0]):
            try:
                done = subprocess.run(command, capture_output=True, text=True)
            except OSError:
                continue
            return done.stdout.strip() if done.returncode == 0 else ""
    return None


def parse_request(body):
    """A GUI request (JSON) as a dict, see parse_state."""
    return parse_state(json.loads(body))


def parse_state(data, nested=False):
    """A GUI request as a dict: image name, settings, erase boxes and
    lassos, keep areas and strokes, highlight and pen strokes, moved areas,
    crop box or quad (an
    upright whole-pixel quad becomes a box), the angle the photo is shown turned by,
    the part of the cleaned image that shows (see view_region), GUI
    state, the name to save it as instead (`save_as`, see version_path), and the images added to it:
    each its name, its matrix and, as `state`, what it is rendered with (a request like this one, of
    which the
    images added to it in turn are left out: `nested`)."""
    if not isinstance(data, dict):
        raise ValueError("a request is a JSON object")
    given = data.get("settings", {})
    if not isinstance(given, dict):
        raise ValueError("the settings are a JSON object")
    settings = {
        key: clamp_setting(key, given.get(key, spec["default"])) for key, spec in SETTINGS.items()
    }
    gui = data.get("gui")
    erase = [as_box(b) for b in data.get("erase", [])]
    if not all(erase):
        raise ValueError("erase boxes need 4 numbers")
    lassos = [as_points(p, 3) for p in data.get("erase_lassos", [])]
    if not all(lassos):
        raise ValueError("erase lassos need at least 3 x,y points")
    keep = [as_stroke(k) for k in data.get("keep_strokes", [])]
    if not all(keep):
        raise ValueError("keep strokes need a width and x,y points")
    keep_areas = [as_points(p, 3) for p in data.get("keep_areas", [])]
    if not all(keep_areas):
        raise ValueError("keep areas need at least 3 x,y points")
    highlights = [as_stroke(k) for k in data.get("highlight_strokes", [])]
    if not all(highlights):
        raise ValueError("highlight strokes need a width and x,y points")
    local = [as_local(k) for k in data.get("highlight_areas", [])]
    if not all(local):
        raise ValueError("highlighted parts need brush strokes, floor, core and min_area")
    pen = [as_pen(k) for k in data.get("pen_strokes", [])]
    if not all(pen):
        raise ValueError("pen strokes need a width, a colour and x,y points")
    areas = [as_area(k) for k in data.get("move_areas", [])]
    if not all(areas):
        raise ValueError("moved areas need at least 3 x,y points and a matrix of 6 numbers")
    pastes = [as_paste(k) for k in data.get("pasted_images", [])]
    if not all(pastes):
        raise ValueError("pasted images need a file, a size and a matrix of 6 numbers")
    areas = with_pastes(areas, pastes)
    links = []
    for value in [] if nested else data.get("linked_images", []):
        link = as_link(value)
        if not link:
            raise ValueError("added images need a name and a matrix of 6 numbers")
        if value.get("state") is not None:
            link["state"] = parse_state({**value["state"], "name": link["name"]}, True)
        links.append(link)
    view = data.get("view")
    if view is not None:
        if not isinstance(view, dict) or "scale" not in view:
            raise ValueError("the view needs a scale and a box of 4 numbers")
        scale, shows = float(view["scale"]), view.get("box")
        if shows is not None:
            shows = [float(v) for v in shows]
        if not (
            np.isfinite(scale)
            and scale > 0
            and (shows is None or (len(shows) == 4 and all(np.isfinite(v) for v in shows)))
        ):
            raise ValueError("the view needs a scale and a box of 4 numbers")
        view = {"scale": scale, "box": shows, "pen": view.get("pen") is True}
    crop = data.get("crop")
    if crop is not None and not (crop := as_box(crop)):
        raise ValueError("the crop box needs 4 numbers")
    quad = data.get("crop_quad")
    if quad is not None:
        if not (quad := as_points(quad, 4, 4)):
            raise ValueError("the crop quad needs 4 x,y points")
        crop, quad = (quad_box(quad), None) if quad_box(quad) else (None, quad)
    angle = float(data.get("angle") or 0)
    save_as = data.get("save_as")
    if save_as is not None and not isinstance(save_as, str):
        raise ValueError("the name to save as is a string")
    return dict(
        name=str(data["name"]),
        save_as=save_as,
        settings=settings,
        erase=erase,
        lassos=lassos,
        keep=keep,
        keep_areas=keep_areas,
        highlights=highlights,
        local=local,
        pen=pen,
        areas=areas,
        links=links,
        view=view,
        crop=crop,
        quad=quad,
        angle=angle if np.isfinite(angle) else 0.0,
        gui=gui if isinstance(gui, dict) else None,
    )


def crop_labels(labels, crop, quad):
    """Labels of the blobs in label image `labels` that touch the crop box or
    quad (all of them without either)."""
    if quad is not None:
        x0, y0, x1, y1 = quad_bbox(quad, labels.shape)
        inside = polygon_mask((y1 - y0, x1 - x0), [(x - x0, y - y0) for x, y in quad])
        found = labels[y0:y1, x0:x1][inside]
    elif crop is not None:
        x0, y0, x1, y1 = clamp_crop(crop, labels.shape)
        found = labels[y0:y1, x0:x1]
    else:
        return None
    found = np.unique(found)
    return found[found > 0]


def make_handler(session):
    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *args):  # keep the terminal quiet
            pass

        def send(self, status, body, content_type, headers=None):
            try:
                self.send_response(status)
                self.send_header("Content-Type", content_type)
                for key, value in (headers or {}).items():
                    self.send_header(key, value)
                self.send_header("Content-Length", str(len(body)))
                self.send_header("Cache-Control", "no-store")
                self.end_headers()
                self.wfile.write(body)
            except (BrokenPipeError, ConnectionResetError):
                # The GUI cancels a preview that a newer one replaces, so the
                # connection may be gone by the time the reply is ready.
                pass

        def send_json(self, obj, status=200):
            self.send(status, json.dumps(obj).encode(), "application/json")

        def do_GET(self):
            url = urlparse(self.path)
            try:
                if url.path in GUI_FILES:
                    name, content_type = GUI_FILES[url.path]
                    self.send(200, (UI_DIR / name).read_bytes(), content_type)
                elif url.path == "/api/figures":
                    # Asked for over and over, to show images that appear.
                    self.send_json({"figures": session.figures()})
                elif url.path == "/api/state":
                    self.send_json(
                        {
                            "figures": session.figures(),
                            "start": session.start,
                            "dirs": session.shown_dirs(),
                            "settings": SETTINGS_FOR_GUI,
                        }
                    )
                elif url.path.startswith("/api/original/"):
                    name = unquote(url.path[len("/api/original/") :])
                    src = source_of(session.path(name))
                    self.send(
                        200, src.read_bytes(), IMAGE_TYPES.get(src.suffix.lower(), "image/png")
                    )
                elif url.path.startswith("/api/image/"):
                    # The image as it is now: edited, or still the photo.
                    path = session.path(unquote(url.path[len("/api/image/") :]))
                    path = path if path.exists() else source_of(path)
                    self.send(
                        200, path.read_bytes(), IMAGE_TYPES.get(path.suffix.lower(), "image/png")
                    )
                elif url.path.startswith("/api/saved/"):
                    name = unquote(url.path[len("/api/saved/") :])
                    self.send_json(saved_state(session.path(name)))
                else:
                    self.send_json({"error": "not found"}, 404)
            except KeyError:
                self.send_json({"error": "unknown image"}, 404)
            except OSError as e:
                self.send_json({"error": str(e)}, 500)

        def do_POST(self):
            url = urlparse(self.path)
            body = self.rfile.read(int(self.headers.get("Content-Length", 0)))
            if url.path == "/api/chdir":
                # Show another directory's images: the one in "path", or
                # else the one chosen in the desktop's dialog ("ask": there
                # is none, the page asks for the path; "cancelled": it was
                # closed). Or those of the directory of an image, to open
                # that one ("start" in the reply, if it is there): the
                # image in "path", the one called "name" (listed before),
                # or with "image" the one chosen in the dialog.
                try:
                    asked = json.loads(body or b"{}")
                    asked = asked if isinstance(asked, dict) else {}
                    chosen = asked.get("name") or asked.get("path")
                    if not isinstance(chosen, str) or not chosen.strip():
                        here = Path(session.dirs[0]).resolve() if session.dirs else Path.cwd()
                        chosen = (choose_image if asked.get("image") else choose_directory)(here)
                    if not chosen:
                        self.send_json({"ask": True} if chosen is None else {"cancelled": True})
                    else:
                        figures, start = session.open_image(chosen.strip())
                        self.send_json(
                            {"figures": figures, "dirs": session.shown_dirs(), "start": start}
                        )
                except (ValueError, OSError) as e:
                    self.send_json({"error": str(e)}, 400)
                return
            if url.path == "/api/paste":
                # A picture to paste into an image (the body is its file):
                # it is kept, and the reply says under what name.
                try:
                    file, size = keep_pasted(body)
                    self.send_json({"file": file, "size": list(size)})
                except (ValueError, OSError) as e:
                    self.send_json({"error": str(e)}, 400)
                return
            if url.path == "/api/show":
                # Show the images of the directories "dirs" (absolute paths) instead,
                # starting on the image at path "start": `gui scan_image PATH...` asks
                # this, of the server whose page is at http://scan_image.localhost.
                try:
                    asked = json.loads(body or b"{}")
                    dirs = asked.get("dirs") if isinstance(asked, dict) else None
                    if not isinstance(dirs, list) or not all(isinstance(d, str) for d in dirs):
                        raise ValueError("dirs is a list of paths")
                    start = asked.get("start")
                    session.show(dirs, Path(start) if isinstance(start, str) and start else None)
                    self.send_json({"dirs": session.shown_dirs(), "start": session.start})
                except (ValueError, OSError) as e:
                    self.send_json({"error": str(e)}, 400)
                return
            if url.path == "/api/delete":
                # The image goes to the trash; the reply lists those left.
                try:
                    asked = json.loads(body or b"{}")
                    name = asked.get("name") if isinstance(asked, dict) else None
                    linked = asked.get("linked") if isinstance(asked, dict) else None
                    figures, kept = session.delete(
                        name if isinstance(name, str) else "",
                        [n for n in linked if isinstance(n, str)]
                        if isinstance(linked, list)
                        else [],
                    )
                    print(
                        f"Moved {name} to the trash"
                        + (" (kept for the images it is added to)" if kept else ""),
                        flush=True,
                    )
                    self.send_json({"figures": figures, "kept": kept})
                except KeyError:
                    self.send_json({"error": "unknown image"}, 404)
                except (ValueError, OSError) as e:
                    self.send_json({"error": str(e)}, 400)
                return
            try:
                req = parse_request(body)
                name, settings, erase, lassos, crop, quad, keep = (
                    req[k] for k in ("name", "settings", "erase", "lassos", "crop", "quad", "keep")
                )
                keep_areas = req["keep_areas"]
                req["areas"] = found_pastes(req["areas"], session.path(name))
                photo = session.photo(name, settings["paper_px"])
                if url.path == "/api/blobs":
                    # Sizes of all solid blobs, ignoring min_area, for the
                    # GUI's histogram: distinct areas, how many blobs have
                    # each, and the 95th percentile. With a crop, only
                    # blobs touching it count, with their whole area (as
                    # min_area sees them).
                    labels, areas = photo.blobs(settings["core"])
                    inside = crop_labels(labels, crop, quad)
                    if inside is not None:
                        areas = areas[inside - 1]
                    sizes, counts = np.unique(areas, return_counts=True)
                    p95 = int(np.ceil(np.percentile(areas, 95))) if len(areas) else 0
                    self.send_json({"sizes": sizes.tolist(), "counts": counts.tolist(), "p95": p95})
                    return
                if url.path == "/api/inkbox":
                    # Crop quad around the ink, upright in the photo as the
                    # GUI shows it (turned by `angle`).
                    h, w = photo.shape
                    alpha = photo.alpha((0, 0, w, h), settings, erase, lassos, keep, keep_areas)
                    move_areas(alpha, None, (0, 0), req["areas"])
                    if req["angle"] % 360 == 0:
                        box = ink_bbox(alpha, pad=INK_PAD)
                        quad = box and [
                            [box[0], box[1]],
                            [box[2], box[1]],
                            [box[2], box[3]],
                            [box[0], box[3]],
                        ]
                    else:
                        quad = rotated_box(alpha, req["angle"], pad=INK_PAD)
                    self.send_json({"quad": quad})
                    return
                if url.path == "/api/optimize":
                    # The settings that suit a highlighted part (its strokes).
                    marked = photo.marked(req["highlights"])
                    if marked is None:
                        raise ValueError("nothing is highlighted")
                    region = region_mask(photo.shape, erase, lassos, crop, quad)
                    kept = photo.kept(keep, keep_areas)
                    if kept is not None:
                        region &= kept > 0.5
                    if any(k.get("subtract") for k in req["highlights"]):
                        found, what = clear_settings(
                            photo.dark, marked, region, settings["edge_px"], settings["floor"]
                        )
                    else:
                        found, what = optimize_settings(
                            photo.dark, marked, region, settings["edge_px"]
                        )
                    self.send_json({"settings": found, "what": what})
                    return
                if url.path == "/api/preview":
                    # Only what shows of the image, no finer than the
                    # screen; the reply says which part of the whole it is.
                    image, region, size = photo.render(
                        settings,
                        erase,
                        lassos,
                        keep,
                        crop,
                        quad,
                        req["pen"],
                        view=req["view"],
                        areas=req["areas"],
                        keep_areas=keep_areas,
                        local=req["local"],
                    )
                    buf = io.BytesIO()
                    image.save(buf, format="PNG", compress_level=1)
                    self.send(
                        200,
                        buf.getvalue(),
                        "image/png",
                        {
                            "X-Region": ",".join(map(str, region)),
                            "X-Size": ",".join(map(str, size)),
                        },
                    )
                elif url.path == "/api/commit":

                    def other(link):
                        # An added image: as the page has it, or as saved.
                        there = session.path(link["name"])
                        with_ = link.get("state") or saved_request(there)
                        with_ = {**with_, "areas": found_pastes(with_["areas"], there)}
                        return session.photo(link["name"], with_["settings"]["paper_px"]), with_

                    path = session.path(name)
                    # "Save As": another version of the image, under a name
                    # of its own, cleaned from a copy of the same photo. The
                    # image itself stays as it was last committed.
                    version = (
                        version_path(path, req["save_as"]) if req["save_as"] is not None else None
                    )
                    image = render_all(photo, req, req["links"], other)
                    crop = (
                        quad_bbox(quad, photo.shape)
                        if quad is not None
                        else clamp_crop(crop, photo.shape)
                    )
                    made, first = [], path
                    if version:
                        made, path = start_version(path, version), version
                    try:
                        message = commit(
                            path,
                            image,
                            settings,
                            erase,
                            crop,
                            req["gui"],
                            quad,
                            lassos,
                            keep,
                            req["pen"],
                            req["areas"],
                            keep_areas,
                            req["highlights"],
                            req["local"],
                            [
                                {"path": session.path(k["name"]), "matrix": k["matrix"]}
                                for k in req["links"]
                            ],
                        )
                    except Exception:
                        for f in made:
                            f.unlink(missing_ok=True)
                        raise
                    if version:
                        message = (
                            f"Saved {shown(path)}, a new version of {shown(first)}. "
                            f"Its original is {shown(made[0])}."
                        )
                    print(message, flush=True)
                    # A photo that is not a PNG is listed as its cleaned PNG
                    # from now on: `name` is what the image is called now.
                    figures = session.figures()
                    self.send_json(
                        {
                            "message": message,
                            "figures": figures,
                            "name": shown(path.with_suffix(".png")),
                            "saved": saved_state(path),
                        }
                    )
                else:
                    self.send_json({"error": "not found"}, 404)
            except KeyError:
                self.send_json({"error": "unknown image"}, 404)
            except (ValueError, TypeError, OverflowError) as e:
                self.send_json({"error": str(e)}, 400)
            except OSError as e:
                self.send_json({"error": str(e)}, 500)

    return Handler


# Margin in pixels that the GUI's "Crop to ink" button leaves around the ink.
INK_PAD = 40

SETTINGS_FOR_GUI = {k: {f: v for f, v in s.items() if f != "type"} for k, s in SETTINGS.items()}


def restart_when_changed(session, port):
    """Start this script again, in place of this server, when its file has
    changed (and still compiles): on the same port (None: on the socket that
    systemd handed over, which the new one inherits), with the directories it
    shows now, so that the page that is open goes on with the new one. The
    page keeps what is edited; reload it for changes to the page itself,
    whose files are read each time they are asked for."""
    script = Path(__file__).resolve()

    def stamp():
        try:
            return script.stat().st_mtime_ns
        except OSError:
            return None

    seen = stamp()
    while True:
        time.sleep(1)
        now = stamp()
        if now is None or now == seen:
            continue
        seen = now
        try:
            compile(script.read_bytes(), str(script), "exec")
        except (SyntaxError, ValueError, OSError):
            continue  # half written, or wrong: go on as it is until it changes again
        print("gui scan_image has changed: starting it again", flush=True)
        where = [] if port is None else ["--no-browser", "--local", "--port", str(port)]
        os.execv(
            sys.executable,
            [sys.executable, str(script), *where, *(str(Path(d).resolve()) for d in session.dirs)],
        )


def run_gui(dirs, port, start=None, open_browser=True):
    """Serve the GUI's page for the images of `dirs`: on the socket that
    systemd handed over if it started this (see ../serve.py; with no `dirs`
    then, those shown last, or else the home directory's), or on `port` of
    127.0.0.1 (any free one if it is taken) until Ctrl+C."""
    hosted = serve.activated() is not None
    if hosted and not dirs:
        try:
            dirs = [Path(d) for d in json.loads(SHOWN_FILE.read_text())["dirs"]]
            dirs = [d for d in dirs if d.is_absolute() and d.is_dir()]
        except (OSError, ValueError, KeyError, TypeError):
            dirs = []
        dirs = dirs or [Path.home()]
    session = Session(dirs, start, SHOWN_FILE if hosted else None)
    server = serve.start("scan_image", make_handler(session), port, or_any=True)
    threading.Thread(
        target=restart_when_changed,
        args=(session, None if hosted else server.server_address[1]),
        daemon=True,
    ).start()
    server.run("Image Scanner", open_browser)
    server.server_close()


# Command line ------------------------------------------------------------------


def box(text):
    try:
        x0, y0, x1, y1 = (int(v) for v in text.split(","))
    except ValueError:
        raise argparse.ArgumentTypeError("expected x0,y0,x1,y1 (pixels)")
    return x0, y0, x1, y1


def points(n_min, n_max=None):
    """Argument type: x,y,x,y,... with n_min to n_max points."""

    def parse(text):
        try:
            v = [float(t) for t in text.split(",")]
        except ValueError:
            v = []
        pts = as_points(zip(v[::2], v[1::2]), n_min, n_max) if len(v) % 2 == 0 else None
        if not pts:
            raise argparse.ArgumentTypeError(
                f"expected x,y pairs ({n_min}{'' if n_max == n_min else ' or more'} points)"
            )
        return pts

    return parse


def stroke(erase):
    """Argument type: a highlight stroke, WIDTH,x,y,x,y,..."""

    def parse(text):
        width, _, rest = text.partition(",")
        try:
            found = as_stroke({"width": float(width), "points": points(1)(rest), "erase": erase})
        except (ValueError, argparse.ArgumentTypeError):
            found = None
        if not found:
            raise argparse.ArgumentTypeError("expected WIDTH,x,y,... (pixels; 1 or more points)")
        return found

    return parse


def highlight(text):
    """Argument type: a highlighted part with settings of its own,
    FLOOR,CORE,MIN_AREA,WIDTH,x,y,x,y,... (one brush stroke)."""
    values = text.split(",", 3)
    try:
        found = as_local(
            {"strokes": [stroke(False)(values[3])], **dict(zip(LOCAL_SETTINGS, map(float, values)))}
        )
    except (ValueError, IndexError, argparse.ArgumentTypeError):
        found = None
    if not found:
        raise argparse.ArgumentTypeError("expected FLOOR,CORE,MIN_AREA,WIDTH,x,y,...")
    return found


def link(text):
    """Argument type: an image to add, A,B,C,D,E,F,PATH."""
    values = text.split(",", 6)
    found = len(values) == 7 and as_link({"name": values[6], "matrix": values[:6]})
    if not found:
        raise argparse.ArgumentTypeError("expected A,B,C,D,E,F,PATH (6 numbers and an image)")
    return found


def pen_stroke(erase):
    """Argument type: a pen stroke, WIDTH,COLOR,x,y,x,y,... (an eraser
    stroke has no colour)."""

    def parse(text):
        width, _, rest = text.partition(",")
        color = None
        if not erase:
            color, _, rest = rest.partition(",")
        try:
            found = as_pen(
                {
                    "width": float(width),
                    "points": points(1)(rest),
                    "erase": erase,
                    "color": "#" + (color or "").lstrip("#"),
                }
            )
        except (ValueError, argparse.ArgumentTypeError):
            found = None
        if not found:
            raise argparse.ArgumentTypeError(
                f"expected WIDTH,{'' if erase else 'RRGGBB,'}x,y,... (pixels; 1 or more points)"
            )
        return found

    return parse


def area(erase, copy=False):
    """Argument type: a moved (or copied) area, A,B,C,D,E,F,x,y,x,y,... (one
    that only erases has no matrix)."""

    def parse(text):
        try:
            v = [float(t) for t in text.split(",")]
        except ValueError:
            v = []
        n = 0 if erase else 6
        found = (
            len(v) >= n
            and (len(v) - n) % 2 == 0
            and as_area(
                {
                    "points": list(zip(v[n::2], v[n + 1 :: 2])),
                    "matrix": v[:n],
                    "erase": erase,
                    "copy": copy,
                }
            )
        )
        if not found:
            raise argparse.ArgumentTypeError(
                f"expected {'' if erase else 'A,B,C,D,E,F,'}x,y,... (3 or more points)"
            )
        return found

    return parse


def gui_dirs(args):
    """The directories whose images the GUI offers for command-line paths
    `args` (the current directory if none), and the image to start on: the
    first file given."""
    dirs, start = [], None
    for arg in args or ["."]:
        path = Path(os.path.abspath(arg))
        if path.is_dir():
            if in_originals(path):
                sys.exit(
                    f"error: {arg} keeps the originals of edited images; "
                    "open the directory it is in instead"
                )
            if not images_in(path):
                print(f"note: no images in {arg} yet", file=sys.stderr)
            dirs.append(path)
            continue
        path = resolve(arg)
        # An image whose original was moved away is listed as its cleaned PNG.
        if start is None:
            start = path if path in images_in(path.parent) else path.with_suffix(".png")
        dirs.append(path.parent)
    return list(dict.fromkeys(dirs)), start


def main():
    parser = argparse.ArgumentParser(
        prog="gui scan_image",
        description=__doc__.split("\n\n")[0],
        epilog="Without --batch, a web GUI opens in the browser. Committing moves the "
        f"original to {ORIGINALS_DIR}/ next to the image, with the settings used, "
        "and saves the cleaned PNG in its place.",
    )
    parser.add_argument(
        "paths",
        nargs="*",
        metavar="PATH",
        help="image files or directories (GUI: a directory offers its "
        "images, a file those next to it, starting on it; default: "
        "the current directory). --batch: image files",
    )
    parser.add_argument(
        "--batch", action="store_true", help="clean and commit directly, without the GUI"
    )
    for key, spec in SETTINGS.items():
        parser.add_argument(
            "--" + key.replace("_", "-"),
            type=spec["type"],
            default=spec["default"],
            choices=spec.get("choices"),
            help=spec["help"] + " (default: %(default)s)",
        )
    parser.add_argument(
        "--erase",
        type=box,
        action="append",
        default=[],
        metavar="X0,Y0,X1,Y1",
        help="pixel box (in the original photo) to blank out, e.g. a stray mark; repeatable",
    )
    parser.add_argument(
        "--erase-lasso",
        type=points(3),
        action="append",
        default=[],
        metavar="X,Y,X,Y,...",
        help="polygon (pixels of the original photo) to blank out; repeatable",
    )
    # Both into one list: an eraser stroke acts on the strokes given before it.
    parser.add_argument(
        "--keep-area",
        type=points(3),
        action="append",
        default=[],
        metavar="X,Y,X,Y,...",
        help="polygon (pixels of the original photo) to keep. With "
        "any, only what is inside them is kept, less what is "
        "erased; repeatable",
    )
    parser.add_argument(
        "--keep-stroke",
        type=stroke(False),
        action="append",
        default=[],
        dest="keep",
        metavar="WIDTH,X,Y,...",
        help="like --keep-area, as a brush stroke of this width along "
        "these points (pixels of the original photo); repeatable",
    )
    parser.add_argument(
        "--keep-erase",
        type=stroke(True),
        action="append",
        dest="keep",
        metavar="WIDTH,X,Y,...",
        help="an eraser stroke, which takes away from the "
        "--keep-stroke ones given before it; repeatable",
    )
    parser.add_argument(
        "--highlight",
        type=highlight,
        action="append",
        default=[],
        metavar="FLOOR,CORE,MIN_AREA,WIDTH,X,Y,...",
        help="these settings instead, under a brush stroke of this width "
        "along these points (pixels of the original photo), blended "
        "into the rest around its edge; repeatable",
    )
    parser.add_argument(
        "--link",
        type=link,
        action="append",
        default=[],
        metavar="A,B,C,D,E,F,PATH",
        help="add image PATH, cleaned as it was last committed: its pixel "
        "x,y goes to the photo point A*x+B*y+C, D*x+E*y+F of this "
        "image, and the output grows to hold both; repeatable",
    )
    parser.add_argument(
        "--pen-stroke",
        type=pen_stroke(False),
        action="append",
        default=[],
        dest="pen",
        metavar="WIDTH,COLOR,X,Y,...",
        help="a pen stroke drawn over the cleaned image: its width, "
        "colour (rrggbb) and points (pixels of the original "
        "photo); repeatable",
    )
    parser.add_argument(
        "--pen-erase",
        type=pen_stroke(True),
        action="append",
        dest="pen",
        metavar="WIDTH,X,Y,...",
        help="an eraser stroke, which takes away from the "
        "--pen-stroke ones given before it; repeatable",
    )
    parser.add_argument(
        "--move-area",
        type=area(False),
        action="append",
        default=[],
        dest="areas",
        metavar="A,B,C,D,E,F,X,Y,...",
        help="move the ink inside these points (pixels of the original "
        "photo) to where the matrix takes it: point x,y goes to "
        "Ax+By+C, Dx+Ey+F; repeatable, each working on the image "
        "as the ones before it left it",
    )
    parser.add_argument(
        "--copy-area",
        type=area(False, True),
        action="append",
        dest="areas",
        metavar="A,B,C,D,E,F,X,Y,...",
        help="like --move-area, but the ink also stays where it was; repeatable",
    )
    parser.add_argument(
        "--move-erase",
        type=area(True),
        action="append",
        dest="areas",
        metavar="X,Y,...",
        help="blank out the polygon through these points in the image "
        "as the --move-area ones given before it left it; "
        "repeatable",
    )
    parser.add_argument(
        "--crop",
        type=box,
        metavar="X0,Y0,X1,Y1",
        help="pixel box (in the original photo) to crop the cleaned image to",
    )
    parser.add_argument(
        "--crop-quad",
        type=points(4, 4),
        metavar="X,Y,X,Y,X,Y,X,Y",
        help="photo positions of the output's top-left, top-right, "
        "bottom-right and bottom-left corners; the region is "
        "resampled into a rectangle (overrides --crop)",
    )
    parser.add_argument(
        "--local",
        action="store_true",
        help="GUI: serve the page from this command until Ctrl+C, instead of "
        "showing the images in the page at http://scan_image.localhost",
    )
    parser.add_argument(
        "--port",
        type=int,
        help="GUI, with --local: its port (default: 8765; any free port if taken)",
    )
    parser.add_argument(
        "--no-browser", action="store_true", help="GUI: do not open a browser window"
    )
    args = parser.parse_args()

    if args.batch:
        if not args.paths:
            parser.error("--batch needs at least one image")
        settings = {key: getattr(args, key) for key in SETTINGS}
        for arg in args.paths:
            path = resolve(arg)
            quad = args.crop_quad
            crop = quad_box(quad) if quad else args.crop
            if quad and crop:
                quad = None  # an upright whole-pixel quad is a plain crop
            try:
                photo = Photo(flatten(source_of(path), settings["paper_px"]))
                crop = quad_bbox(quad, photo.shape) if quad else clamp_crop(crop, photo.shape)
                links = [{"path": resolve(k["name"]), "matrix": k["matrix"]} for k in args.link]

                def other(link):
                    with_ = saved_request(link["path"])
                    return Photo(
                        flatten(source_of(link["path"]), with_["settings"]["paper_px"])
                    ), with_

                req = {
                    "settings": settings,
                    "erase": args.erase,
                    "lassos": args.erase_lasso,
                    "keep": args.keep,
                    "keep_areas": args.keep_area,
                    "local": args.highlight,
                    "pen": args.pen,
                    "areas": args.areas,
                    "crop": None if quad else crop,
                    "quad": quad,
                }
                image = render_all(photo, req, links, other)
                print(
                    commit(
                        path,
                        image,
                        settings,
                        args.erase,
                        crop,
                        None,
                        quad,
                        args.erase_lasso,
                        args.keep,
                        args.pen,
                        args.areas,
                        args.keep_area,
                        [k for part in args.highlight for k in part["strokes"]],
                        args.highlight,
                        links,
                    )
                )
            except ValueError as e:
                sys.exit(f"error: {arg}: {e}")
        return

    if serve.activated() and not args.paths:
        run_gui([], None)  # started by systemd for http://scan_image.localhost
        return
    dirs, start = gui_dirs(args.paths)
    if not (args.local or args.port) and serve.hosted():
        # The page is served already: have it show these images.
        try:
            status, reply = serve.ask(
                "scan_image",
                "POST",
                "/api/show",
                json.dumps(
                    {"dirs": [str(d) for d in dirs], "start": str(start) if start else None}
                ),
                timeout=60,
            )
            if status != 200:
                raise OSError(json.loads(reply).get("error", f"HTTP status {status}"))
        except (OSError, ValueError, AttributeError) as e:
            sys.exit(f"gui scan_image: http://scan_image.localhost can't show that: {e}")
        serve.open_page("scan_image", "Image Scanner", not args.no_browser)
        return
    run_gui(dirs, args.port or 8765, start, open_browser=not args.no_browser)


if __name__ == "__main__":
    main()
