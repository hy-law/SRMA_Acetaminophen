#!/usr/bin/env python3
"""Build Additional file 13 composites for the high-RoB sensitivity.

Style matches the Additional files 5 and 8 builders:
trim near-white margins, letter labels in DejaVu Sans Bold, vertical stack,
PNG + PDF at 150 dpi via Pillow.

13A and 13B are written as separate files so each stays legible. A single
eight-panel page would be taller than the existing additional-file composites
and hard to read when scaled to a manuscript page.

Usage:
  python3 R/build_Add13_composite.py --figdir figures --outdir figures
"""
from __future__ import annotations

import argparse
import os
import sys
import textwrap

from PIL import Image, ImageDraw, ImageFont

FONT_BOLD = "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"
FONT_REG = "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"


def font(path: str, size: int):
    try:
        return ImageFont.truetype(path, size)
    except Exception:
        return ImageFont.load_default()


def load_rgb(path: str) -> Image.Image:
    if not os.path.isfile(path):
        raise FileNotFoundError(path)
    return Image.open(path).convert("RGB")


def trim_white(im: Image.Image, threshold: int = 250, pad: int = 8) -> Image.Image:
    """Crop near-white margins, keep a small pad (same rule as Add5/Add8)."""
    gray = im.convert("L")
    bw = gray.point(lambda p: 0 if p >= threshold else 255)
    bbox = bw.getbbox()
    if not bbox:
        return im
    l, t, r, b = bbox
    l = max(0, l - pad)
    t = max(0, t - pad)
    r = min(im.width, r + pad)
    b = min(im.height, b + pad)
    return im.crop((l, t, r, b))


def find_panel(figdir: str, stem: str) -> str:
    for ext in (".png", ".pdf"):
        p = os.path.join(figdir, stem + ext)
        if os.path.isfile(p):
            if ext == ".pdf":
                raise RuntimeError(
                    f"Found PDF but no PNG for {stem}. "
                    "Re-run R/sensitivity_exclude_highRoB.R to write PNG forests."
                )
            return p
    raise FileNotFoundError(
        f"Missing forest {stem}.png in {figdir}. "
        "Run R/sensitivity_exclude_highRoB.R first."
    )


def wrap_lines(draw: ImageDraw.ImageDraw, text: str, fnt, max_width: int):
    """Wrap a paragraph on spaces; honour existing newlines."""
    out = []
    for para in text.split("\n"):
        words = para.split()
        if not words:
            out.append("")
            continue
        line = words[0]
        for w in words[1:]:
            trial = line + " " + w
            if draw.textlength(trial, font=fnt) <= max_width:
                line = trial
            else:
                out.append(line)
                line = w
        out.append(line)
    return out


def heading_block(width: int, title: str, note: str, side_pad: int = 16):
    """Render a wrapped title + explanatory note as a white banner."""
    # Probe canvas for text measurement, then build the real banner.
    probe = Image.new("RGB", (width, 200), (255, 255, 255))
    draw = ImageDraw.Draw(probe)
    f_title = font(FONT_BOLD, 20)
    f_note = font(FONT_REG, 16)
    # Wrap well before the right edge so the note is 2–3 readable lines,
    # not a single line running the full 2000 px width.
    max_w = min(width - 2 * side_pad, 1550)
    title_lines = wrap_lines(draw, title, f_title, max_w)
    note_lines = wrap_lines(draw, note, f_note, max_w)
    line_gap_t, line_gap_n = 6, 6
    top_pad, mid_pad, bot_pad = 16, 10, 16
    title_lh, note_lh = 20, 16
    h = top_pad
    h += len(title_lines) * (title_lh + line_gap_t) + mid_pad
    h += len(note_lines) * (note_lh + line_gap_n) + bot_pad
    banner = Image.new("RGB", (width, h), (255, 255, 255))
    d = ImageDraw.Draw(banner)
    y = top_pad
    for line in title_lines:
        d.text((side_pad, y), line, fill=(0, 0, 0), font=f_title)
        y += title_lh + line_gap_t
    y += mid_pad - line_gap_t
    for line in note_lines:
        d.text((side_pad, y), line, fill=(0, 0, 0), font=f_note)
        y += note_lh + line_gap_n
    # Hairline under the heading, as a light separator.
    d.line([(side_pad, h - 3), (width - side_pad, h - 3)], fill=(80, 80, 80), width=1)
    return banner


def stack_panels(
    paths,
    labels,
    target_width=2000,
    pad=10,
    label_size=22,
    heading_title=None,
    heading_note=None,
):
    imgs = [trim_white(load_rgb(p)) for p in paths]
    scaled = []
    for im in imgs:
        if im.width != target_width:
            h = int(round(im.height * target_width / im.width))
            im = im.resize((target_width, h), Image.Resampling.LANCZOS)
        scaled.append(im)

    fnt = font(FONT_BOLD, label_size)
    # Allow multi-line labels ("\n"); measure against a probe draw.
    probe = Image.new("RGB", (10, 10), (255, 255, 255))
    pdraw = ImageDraw.Draw(probe)

    label_heights = []
    for lab in labels:
        nlines = lab.count("\n") + 1
        label_heights.append(nlines * (label_size + 6) + 8)

    canvas_w = target_width + 2 * pad
    heading = None
    if heading_title:
        heading = heading_block(canvas_w, heading_title, heading_note or "")

    total_h = pad
    if heading is not None:
        total_h += heading.height + pad
    total_h += sum(im.height + lh + pad for im, lh in zip(scaled, label_heights))

    canvas = Image.new("RGB", (canvas_w, total_h), (255, 255, 255))
    draw = ImageDraw.Draw(canvas)
    y = pad
    if heading is not None:
        canvas.paste(heading, (0, 0))
        y = heading.height + pad

    for im, lab, lh in zip(scaled, labels, label_heights):
        ly = y
        for i, line in enumerate(lab.split("\n")):
            draw.text((pad + 4, ly), line, fill=(0, 0, 0), font=fnt)
            ly += label_size + 6
        y += lh
        canvas.paste(im, (pad, y))
        y += im.height + pad
    return canvas


def save_dual(canvas: Image.Image, out_stem: str):
    png_out = out_stem + ".png"
    pdf_out = out_stem + ".pdf"
    canvas.save(png_out, "PNG", optimize=True)
    # Same 150 dpi convention as R1 Additional files 5 and 8.
    canvas.save(pdf_out, "PDF", resolution=150.0)
    print(
        f"Wrote {os.path.basename(out_stem)} {canvas.size[0]}x{canvas.size[1]} "
        f"png={os.path.getsize(png_out)} pdf={os.path.getsize(pdf_out)}"
    )
    return png_out, pdf_out


# Panel inventory is the Additional file 13 specification, not an analysis choice.
# Individual forests for low-RoB pain at rest at 2–6 h and 6–24 h are also
# written by the R script (k = 2 each) but are omitted here: they are sparse
# and are not named in the Results wording (item A14).
PANELS_13A = [
    ("Forest_PainRest_0to2h_exclHighRoB", "A. Pain at rest 0–2 h"),
    ("Forest_PainRest_2to6h_exclHighRoB", "B. Pain at rest 2–6 h"),
    ("Forest_PainRest_6to24h_exclHighRoB", "C. Pain at rest 6–24 h"),
    ("Forest_PainRest_gt24h_exclHighRoB", "D. Pain at rest >24 h"),
    ("Forest_Opioid_MME_0-24h_exclHighRoB", "E. 24-hour opioid consumption"),
]

PANELS_13B = [
    (
        "Forest_PainRest_0to2h_lowRoBonly",
        "A. Pain at rest 0–2 h — low overall risk of bias only (4 trials)",
    ),
    (
        "Forest_Opioid_MME_0-24h_lowRoBonly",
        "B. 24-hour opioid consumption — low overall risk of bias only\n"
        "(2 trials; sparse analysis, very wide interval)",
    ),
    (
        "Forest_PainMove_0to2h_exclHighRoB",
        "C. Pain on movement 0–2 h — excluding Pettersson 2005\n"
        "(2 trials remaining; sparse analysis)",
    ),
]

HEADING_13A_TITLE = (
    "Additional file 13A. Exclusion of trials at high overall risk of bias "
    "(primary outcomes)"
)
HEADING_13A_NOTE = (
    "Neither Mahajan 2017 nor Pettersson 2005 contributed extractable data to "
    "these five pools, so the REML + Hartung–Knapp estimates are identical to "
    "the primary analysis. Lower values favour intravenous acetaminophen."
)

HEADING_13B_TITLE = (
    "Additional file 13B. Optional analyses: trials at low overall risk of bias, "
    "and pain on movement after exclusion of Pettersson 2005"
)
HEADING_13B_NOTE = (
    "Panel A (4 trials) is the only low-overall-risk-of-bias analysis with more "
    "than two trials. Panels B and C are sparse (two trials) and have very wide "
    "confidence intervals.\n"
    "Low-overall-risk-of-bias analyses of pain at rest at 2–6 hours and 6–24 hours "
    "also contained only two trials each and are not shown. Lower values favour "
    "intravenous acetaminophen."
)


def build(figdir: str, outdir: str, target_width: int = 2000):
    os.makedirs(outdir, exist_ok=True)
    figdir = os.path.abspath(figdir)
    outdir = os.path.abspath(outdir)

    paths_a = [find_panel(figdir, stem) for stem, _ in PANELS_13A]
    labels_a = [lab for _, lab in PANELS_13A]
    canvas_a = stack_panels(
        paths_a,
        labels_a,
        target_width=target_width,
        heading_title=HEADING_13A_TITLE,
        heading_note=HEADING_13A_NOTE,
    )
    save_dual(
        canvas_a,
        os.path.join(outdir, "Additional_file_13A_sensitivity_exclHighRoB"),
    )

    paths_b = [find_panel(figdir, stem) for stem, _ in PANELS_13B]
    labels_b = [lab for _, lab in PANELS_13B]
    canvas_b = stack_panels(
        paths_b,
        labels_b,
        target_width=target_width,
        heading_title=HEADING_13B_TITLE,
        heading_note=HEADING_13B_NOTE,
    )
    save_dual(
        canvas_b,
        os.path.join(outdir, "Additional_file_13B_sensitivity_lowRoB_and_movement"),
    )


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--figdir", required=True, help="Directory containing Forest_*.png")
    p.add_argument("--outdir", required=True, help="Directory for Additional_file_13*")
    p.add_argument("--width", type=int, default=2000, help="Target panel width in pixels")
    args = p.parse_args(argv)
    build(args.figdir, args.outdir, target_width=args.width)
    return 0


if __name__ == "__main__":
    sys.exit(main())
