# -*- coding: utf-8 -*-
"""Figure 1. Participant selection flowchart (CHARLS 2020, primary analytic sample V1).

All counts are read from 01_sample_flow.csv (no hard-coded denominators).
Run:  python make_figureS1_flowchart.py --out <dir>
"""
import argparse
import csv
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch


# --------------------------------------------------------------------------- #
# Data
# --------------------------------------------------------------------------- #
def load_flow(csv_path):
    with open(csv_path, encoding="utf-8-sig", newline="") as f:
        rows = list(csv.DictReader(f))
    steps = []
    for r in rows:
        steps.append({
            "step": r["step"].strip(),
            "retained": int(r["retained"]),
            "excluded": int(r["newly_excluded"]),
            "cum": int(r["cumulative_excluded"]),
        })
    # integrity checks: sequential arithmetic and expected final denominator
    prev = None
    for s in steps:
        if prev is not None:
            assert s["retained"] == prev - s["excluded"], s
        prev = s["retained"]
    assert steps[0]["step"] == "S0_anchor"
    assert steps[0]["retained"] == 19395 and steps[-1]["retained"] == 14248
    assert sum(s["excluded"] for s in steps) == 5147
    return steps


# --------------------------------------------------------------------------- #
# Style
# --------------------------------------------------------------------------- #
NAVY = "#1F3B55"
INK = "#1D2429"
ARROW = "#34536B"
SIDE_HEAD = "#8E2F2F"
SIDE_BODY = "#262C31"
SIDE_EDGE = "#D3C1B7"
SIDE_FILL = "#FCF9F6"
BAND_FILL = "#EDF3F7"
BAND_FINAL = "#DCEAF5"
BAND_EDGE = "#DCE5EC"
FINAL_FILL = "#E7F1F9"

# main retained labels (row 0 = starting sample; rows 1..9 = after S1..S9;
# row 10 = final analytic sample after S10)
MAIN_LABELS = [
    "CHARLS 2020 respondents",
    "Aged \u226545 years",
    "Health-module record available",
    "Self-completed health interview",
    "No current stroke",
    "No current memory-related disease",
    "Complete core demographic data",
    "Valid physical activity skip pattern",
    "Complete CES-D-10 responses",
    "Complete lifestyle components",
    "Primary analytic sample",
]

# exclusion criteria for S1..S10, aligned with the gap before rows 1..10
EXCL_LABELS = [
    "Age <45 years or missing",
    "No health-module record",
    "Proxy health interview",
    "Current physician-diagnosed stroke",
    "Current physician-diagnosed\nmemory-related disease",
    "Incomplete core demographic data",
    "Invalid physical activity skip patterns",
    "Incomplete CES-D-10 responses",
    "Incomplete lifestyle components",
    "Missing or invalid word-recall responses",
]

STAGES = [
    ("IDENTIFICATION", 0, 0),
    ("SCREENING", 1, 3),
    ("ELIGIBILITY", 4, 5),
    ("DATA\nCOMPLETENESS", 6, 9),
    ("INCLUDED", 10, 10),
]


# --------------------------------------------------------------------------- #
# Drawing
# --------------------------------------------------------------------------- #
def draw(steps, out_png):
    W = 6.30
    n = len(steps)                     # 11 retained-state boxes
    box_h, gap = 0.45, 0.18
    top0, bottom0 = 0.08, 0.08
    H = top0 + n * box_h + (n - 1) * gap + bottom0

    stage_x, stage_w = 0.06, 0.90
    main_x, main_w = 1.06, 2.36
    side_x, side_w = 3.57, 2.65
    cx = main_x + main_w / 2
    side_h = 0.42

    plt.rcParams.update({
        "font.family": "Arial",
        "font.size": 8,
        "axes.linewidth": 0,
    })
    fig = plt.figure(figsize=(W, H), dpi=600)
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, W)
    ax.set_ylim(H, 0)                  # top-down coordinates (inches)
    ax.axis("off")

    def top_of(j):
        return top0 + j * (box_h + gap)

    # --- stage bands ----------------------------------------------------- #
    for label, j0, j1 in STAGES:
        y0 = top_of(j0) - 0.045
        y1 = top_of(j1) + box_h + 0.045
        final = (j1 == n - 1)
        ax.add_patch(FancyBboxPatch(
            (stage_x, y0), stage_w, y1 - y0,
            boxstyle="round,pad=0,rounding_size=0.05",
            linewidth=0.5, edgecolor=BAND_EDGE,
            facecolor=BAND_FINAL if final else BAND_FILL,
            zorder=1,
        ))
        ax.text(stage_x + stage_w / 2, (y0 + y1) / 2, label,
                ha="center", va="center", fontsize=7.2, fontweight="bold",
                color=NAVY, linespacing=1.35, zorder=4)

    # --- retained-state boxes -------------------------------------------- #
    for j, s in enumerate(steps):
        y = top_of(j)
        final = (j == n - 1)
        ax.add_patch(FancyBboxPatch(
            (main_x, y), main_w, box_h,
            boxstyle="round,pad=0,rounding_size=0.045",
            linewidth=1.25 if final else 0.9,
            edgecolor=NAVY,
            facecolor=FINAL_FILL if final else "#FFFFFF",
            zorder=2,
        ))
        weight = "bold" if final else "normal"
        ax.text(cx, y + box_h / 2 - 0.055, MAIN_LABELS[j],
                ha="center", va="center", fontsize=8.8, fontweight=weight,
                color=INK, zorder=5)
        ax.text(cx, y + box_h / 2 + 0.075, f"N = {s['retained']:,}",
                ha="center", va="center", fontsize=9.4, fontweight="bold",
                color=NAVY, zorder=5)

    # --- vertical flow arrows --------------------------------------------- #
    for j in range(n - 1):
        y_a = top_of(j) + box_h
        y_b = top_of(j + 1)
        ax.add_patch(FancyArrowPatch(
            (cx, y_a), (cx, y_b),
            arrowstyle="-|>", mutation_scale=7.2,
            linewidth=0.85, color=ARROW,
            shrinkA=0, shrinkB=0, zorder=3,
        ))
        mid_y = (y_a + y_b) / 2

        # exclusion box in the side column, centred on this transition
        s = steps[j + 1]
        ax.add_patch(FancyBboxPatch(
            (side_x, mid_y - side_h / 2), side_w, side_h,
            boxstyle="round,pad=0,rounding_size=0.035",
            linewidth=0.65, edgecolor=SIDE_EDGE, facecolor=SIDE_FILL,
            zorder=2,
        ))
        ax.add_patch(FancyArrowPatch(
            (cx + 0.01, mid_y), (side_x, mid_y),
            arrowstyle="-|>", mutation_scale=6.0,
            linewidth=0.7, color=ARROW,
            shrinkA=0, shrinkB=0, zorder=3,
        ))

        lines = [f"Excluded: n = {s['excluded']:,}"] + EXCL_LABELS[j].split("\n")
        step_y = 0.106
        y_first = mid_y - step_y * (len(lines) - 1) / 2
        for k, line in enumerate(lines):
            ax.text(side_x + 0.105, y_first + k * step_y, line,
                    ha="left", va="center",
                    fontsize=8.05 if k == 0 else 7.85,
                    fontweight="bold" if k == 0 else "normal",
                    color=SIDE_HEAD if k == 0 else SIDE_BODY,
                    zorder=5)

    out_png = Path(out_png)
    out_png.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(out_png, dpi=600, facecolor="white")
    plt.close(fig)
    print(f"written {out_png}  ({out_png.stat().st_size:,} bytes; {W} x {H:.2f} in, aspect H/W={H/W:.4f})")
    return H / W


def main():
    ap = argparse.ArgumentParser()
    repo = Path(__file__).resolve().parents[1]
    ap.add_argument("--csv", default=str(repo / "analysis_output" / "01_sample_flow.csv"))
    ap.add_argument("--out", default=str(repo / "figures"))
    args = ap.parse_args()
    steps = load_flow(args.csv)
    draw(steps, Path(args.out) / "Figure1_participant_flow.png")


if __name__ == "__main__":
    main()
