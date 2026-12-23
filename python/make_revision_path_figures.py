import csv
from pathlib import Path
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch

REPO = Path(__file__).resolve().parents[1]
OUT = REPO / "figures"
OUT.mkdir(parents=True, exist_ok=True)
MED = REPO / "analysis_output" / "12_mediation.csv"
rows = list(csv.DictReader(MED.open(encoding="utf-8-sig")))
D = {(r["exposure"], r["path"]): r for r in rows}

def val(x, p):
    r = D[(x, p)]
    return float(r["estimate"]), float(r["ci_low"]), float(r["ci_high"])

def box(ax, xy, w, h, text, fc="#F7F9FC", ec="#375A7F", fs=11):
    x, y = xy
    p = FancyBboxPatch((x-w/2, y-h/2), w, h, boxstyle="round,pad=0.02,rounding_size=0.025",
                       linewidth=1.4, edgecolor=ec, facecolor=fc)
    ax.add_patch(p)
    ax.text(x, y, text, ha="center", va="center", fontsize=fs, color="#17202A")
    return p

def arrow(ax, a, b, color="#4D4D4D", connectionstyle="arc3,rad=0"):
    ax.annotate("", xy=b, xytext=a, arrowprops=dict(arrowstyle="-|>", lw=1.5, color=color,
                                                    shrinkA=2, shrinkB=2, connectionstyle=connectionstyle))

def panel(ax, x, title):
    a = val(x, "a"); b = val(x, "b"); cp = val(x, "cprime"); tot = val(x, "total"); ind = val(x, "indirect")
    xlabel = "Physical activity\n(standardized)" if x == "PA" else "Unhealthy lifestyle score\n(standardized)"
    ax.set_xlim(0, 1); ax.set_ylim(0, 1); ax.axis("off")
    ax.text(.5, .98, title, ha="center", va="top", fontsize=13, fontweight="bold")
    box(ax, (.16, .52), .26, .15, xlabel)
    box(ax, (.50, .79), .29, .14, "Depressive symptoms\n(standardized)")
    box(ax, (.84, .52), .27, .15, "Cognitive function\n(standardized)")
    arrow(ax, (.25, .59), (.41, .73), "#B2182B")
    arrow(ax, (.59, .73), (.75, .59), "#2166AC")
    arrow(ax, (.30, .52), (.70, .52), "#5E3C99")
    ax.text(.27, .84, f"a = {a[0]:.4f}\n95% CI [{a[1]:.4f}, {a[2]:.4f}]", ha="center", va="center", fontsize=9.2, color="#B2182B")
    ax.text(.74, .84, f"b = {b[0]:.4f}\n95% CI [{b[1]:.4f}, {b[2]:.4f}]", ha="center", va="center", fontsize=9.2, color="#2166AC")
    ax.text(.50, .45, f"c' = {cp[0]:.4f}  95% CI [{cp[1]:.4f}, {cp[2]:.4f}]", ha="center", va="center", fontsize=9.5, color="#5E3C99")
    ax.text(.50, .29, f"Total association c = {tot[0]:.4f}  95% CI [{tot[1]:.4f}, {tot[2]:.4f}]", ha="center", fontsize=10)
    ax.text(.50, .18, f"Indirect association a × b = {ind[0]:.4f}\nBootstrap 95% CI [{ind[1]:.4f}, {ind[2]:.4f}]\nProportion of total association = {100*float(D[(x,'indirect')]['proportion']):.1f}%",
            ha="center", va="center", fontsize=10, color="#7B2700",
            bbox=dict(boxstyle="round,pad=.45", fc="#FFF8EB", ec="#C78B32"))
    ax.text(.50, .04, "Cross-sectional decomposition; no temporal or causal ordering is implied.",
            ha="center", fontsize=9, style="italic", color="#555555")

fig, axes = plt.subplots(2, 1, figsize=(10, 11))
panel(axes[0], "PA", "Model A: Physical activity")
panel(axes[1], "UL", "Model B: Unhealthy lifestyle")
fig.suptitle("Path diagrams for the decomposition of concurrent associations", fontsize=16, fontweight="bold", y=.995)
fig.tight_layout(rect=[0, 0, 1, .98], h_pad=1.0)
fig.savefig(OUT / "Figure3_mediation_paths.png", dpi=400, bbox_inches="tight")
plt.close(fig)

# Participant flowchart (Figure 1) -- canonical generator: make_figureS1_flowchart.py
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from make_figureS1_flowchart import load_flow, draw

_flow_csv = REPO / "analysis_output" / "01_sample_flow.csv"
draw(load_flow(_flow_csv), OUT / "Figure1_participant_flow.png")
print("Figures written to", OUT)
