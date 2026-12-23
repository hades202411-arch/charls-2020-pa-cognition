# -*- coding: utf-8 -*-
"""
Figure 4. Restricted cubic spline (natural cubic spline) dose-response curve:
category-derived physical activity vs. standardized cognitive function.

Inputs (all from the reanalysis, N = 14,248):
  - 16_rcs_prediction_grid.csv : prediction grid exported by 62_rcs_prediction.R
      columns: PA (MET-min/week), fit, se_hc3, lo_hc3, hi_hc3, lo_ols, hi_ols
  - physical activity values of the 14,248 participants (rug/histogram panel)

Model fact sheet (reproduced from 60_revision_outputs.R lines 141-151):
  COG_z ~ ns(PA1000, knots = median, Boundary.knots = 10th/90th pct) + covariates
  knots: 198, 3,348, 12,078 MET-min/week; LRT p = 3.46e-7 (df = 1); R2 = 0.2753
  turning point (quadratic model): 3,031 MET-min/week; 7,315 above.
"""
import csv
import os
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.lines import Line2D

REPO = Path(__file__).resolve().parents[1]
OUT = REPO / "figures" / "Figure4_rcs_dose_response.png"
GRID = REPO / "analysis_output" / "16_rcs_prediction_grid.csv"
SAMPLE = Path(os.environ.get("CHARLS_CLEAN_DATASET", str(REPO / "data" / "clean_dataset.csv")))
if not SAMPLE.exists():
    raise SystemExit(
        "Participant-level cleaned dataset not found: " + str(SAMPLE) + "\n"
        "This dataset is not redistributed. Rebuild it from the public CHARLS 2020 release "
        "with R/30_setup_fresh.R -> R/40_integrated_cleaning.R -> R/50_v4_analysis.R, then set "
        "the CHARLS_CLEAN_DATASET environment variable to its path.")

if len(sys.argv) >= 3 and sys.argv[1] == "--out":
    OUT = Path(sys.argv[2])
    OUT.mkdir(parents=True, exist_ok=True)
    OUT = OUT / "Figure4_rcs_dose_response.png"

plt.rcParams.update({
    "font.family": "Arial",
    "font.size": 9.5,
    "axes.linewidth": 0.8,
    "axes.edgecolor": "#262626",
    "xtick.major.width": 0.8,
    "ytick.major.width": 0.8,
    "xtick.direction": "out",
    "ytick.direction": "out",
})

# ------------------------------------------------------------------ data ----
with open(GRID, encoding="utf-8") as f:
    rows = list(csv.DictReader(f))
pa = np.array([float(r["PA"]) for r in rows]) / 1000.0          # 1,000 MET-min/week
fit = np.array([float(r["fit"]) for r in rows])
lo = np.array([float(r["lo_hc3"]) for r in rows])
hi = np.array([float(r["hi_hc3"]) for r in rows])

with open(SAMPLE, encoding="utf-8-sig") as f:
    rd = csv.DictReader(f)
    pa_sample = np.array([float(r["physical_activity"]) for r in rd]) / 1000.0

KNOTS = [0.198, 3.348, 12.078]       # 10th / 50th / 90th percentiles
TURN = 3.031                          # quadratic turning point
N = 14248
ABOVE = 7315

# --------------------------------------------------------------- canvas ----
fig = plt.figure(figsize=(7.0, 4.9), dpi=600)
gs = fig.add_gridspec(2, 1, height_ratios=[4.3, 1.0], hspace=0.07,
                      left=0.095, right=0.985, top=0.965, bottom=0.115)
ax = fig.add_subplot(gs[0])
axh = fig.add_subplot(gs[1], sharex=ax)

C_LINE = "#08519C"
C_BAND = "#9ECAE1"
C_TURN = "#B03A2E"
C_KNOT = "#8C8C8C"

# ------------------------------------------------------------ main panel ----
ax.fill_between(pa, lo, hi, color=C_BAND, alpha=0.45, lw=0, zorder=1)
ax.plot(pa, fit, color=C_LINE, lw=1.9, zorder=3, solid_capstyle="round")

# knots: short ticks hanging from the top axis border (values given in the legend)
data_lo, data_hi = float(lo.min()), float(hi.max())
span = data_hi - data_lo
ymin = data_lo - 0.10 * span
ymax = data_hi + 0.55 * span
for k in KNOTS:
    ax.plot([k, k], [ymax, ymax - 0.035 * span], color=C_KNOT, lw=1.0, zorder=2,
            solid_capstyle="butt")

# turning point
fit_turn = float(fit[np.argmin(np.abs(pa - TURN))])
ax.vlines(TURN, ymin, fit_turn + 0.06 * span, color=C_TURN, ls=(0, (3.2, 2.2)), lw=1.2, zorder=2)
ax.annotate(
    "Turning point 3,031 MET-min/week (95% CI 79–5,983)",
    xy=(TURN, fit_turn), xytext=(0.55, ymax - 0.10 * span),
    fontsize=8.0, color=C_TURN, va="center", ha="left",
    arrowprops=dict(arrowstyle="-", color=C_TURN, lw=0.9,
                    shrinkA=1, shrinkB=2, relpos=(0.0, 0.5)),
)

# statistic block (upper right, empty area)
ax.text(0.985, 0.982,
        "Nonlinearity LRT p = 3.5 × 10$^{-7}$ (df = 1)\n"
        "N = 14,248; 7,315 (51.3%) above turning point",
        transform=ax.transAxes, ha="right", va="top", fontsize=8.0,
        color="#333333", linespacing=1.45)

ax.set_ylim(ymin, ymax)
ax.set_xlim(0, 19.6)
ax.set_ylabel("Predicted standardized cognitive score (z)", labelpad=6)
ax.set_xticks([0, 3, 6, 9, 12, 15, 18])
ax.set_xticklabels(["0", "3,000", "6,000", "9,000", "12,000", "15,000", "18,000"])
ax.yaxis.set_major_locator(plt.MaxNLocator(nbins=5))
ax.yaxis.set_major_formatter(plt.FormatStrFormatter("%.2f"))
ax.tick_params(axis="x", labelbottom=False, length=3.2)
ax.tick_params(axis="y", length=3.2)
ax.spines["top"].set_visible(False)
ax.spines["right"].set_visible(False)
ax.grid(axis="y", color="#E6E6E6", lw=0.6, zorder=0)

legend_handles = [
    Line2D([0], [0], color=C_LINE, lw=1.9, label="Spline estimate"),
    plt.Rectangle((0, 0), 1, 1, fc=C_BAND, alpha=0.55, ec="none",
                  label="Pointwise 95% CI (HC3)"),
    Line2D([0], [0], color=C_KNOT, lw=1.0, label="Knots: 198 / 3,348 / 12,078"),
    Line2D([0], [0], color=C_TURN, lw=1.2, ls=(0, (3.2, 2.2)),
           label="Quadratic turning point"),
]
ax.legend(handles=legend_handles, loc="lower left", bbox_to_anchor=(0.005, 0.01),
          frameon=False, fontsize=7.9, handlelength=1.7, labelspacing=0.45,
          borderaxespad=0.2)

# ------------------------------------------------- bottom distribution -----
bins = np.arange(0, 19.65, 0.45)
axh.hist(pa_sample, bins=bins, color="#B8C4D6", edgecolor="white", lw=0.25)
axh.set_xlim(0, 19.6)
axh.set_xticks([0, 3, 6, 9, 12, 15, 18])
axh.set_xticklabels(["0", "3,000", "6,000", "9,000", "12,000", "15,000", "18,000"])
axh.set_xlabel("Category-derived physical activity (MET-min/week)", labelpad=4)
axh.set_yticks([])
axh.set_ylabel("Participants\nper bin", fontsize=7.6, labelpad=8, rotation=0,
               ha="right", va="center")
axh.tick_params(axis="x", length=3.2)
for s in ("top", "right", "left"):
    axh.spines[s].set_visible(False)
axh.spines["bottom"].set_color("#262626")

OUT.parent.mkdir(parents=True, exist_ok=True)
fig.savefig(OUT, dpi=600)
plt.close(fig)
print("written", OUT, OUT.stat().st_size)
