import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.patches as mpatches
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

fig, ax = plt.subplots(1, 1, figsize=(8, 12))
ax.set_xlim(0, 10)
ax.set_ylim(0, 18)
ax.axis('off')

# Color palette (colorblind-friendly)
BOX_MAIN   = '#2166AC'
BOX_EXCL   = '#D6604D'
BOX_FINAL  = '#1A9850'
TXT_WHITE  = 'white'
TXT_DARK   = '#1A1A2E'
ARROW_CLR  = '#555555'

def draw_box(ax, x, y, w, h, text, facecolor, textcolor='white', fontsize=10, radius=0.3):
    box = FancyBboxPatch((x - w/2, y - h/2), w, h,
                         boxstyle=f"round,pad=0.1,rounding_size={radius}",
                         facecolor=facecolor, edgecolor='white', linewidth=1.5,
                         zorder=3)
    ax.add_patch(box)
    ax.text(x, y, text, ha='center', va='center', fontsize=fontsize,
            fontweight='bold', color=textcolor, zorder=4,
            multialignment='center', linespacing=1.4)

def draw_arrow(ax, x, y_from, y_to):
    ax.annotate('', xy=(x, y_to + 0.05), xytext=(x, y_from - 0.05),
                arrowprops=dict(arrowstyle='->', color=ARROW_CLR,
                                lw=2.0, mutation_scale=18), zorder=2)

def draw_excl_box(ax, x_arrow, y_mid, text):
    ax.annotate('', xy=(x_arrow + 0.1, y_mid),
                xytext=(5.0, y_mid),
                arrowprops=dict(arrowstyle='->', color=BOX_EXCL,
                                lw=1.5, mutation_scale=14), zorder=2)
    box = FancyBboxPatch((5.15, y_mid - 0.52), 4.2, 1.05,
                         boxstyle="round,pad=0.08,rounding_size=0.2",
                         facecolor='#FDDBC7', edgecolor=BOX_EXCL, linewidth=1.2,
                         zorder=3)
    ax.add_patch(box)
    ax.text(7.25, y_mid, text, ha='center', va='center', fontsize=8.5,
            color='#7F0000', zorder=4, multialignment='center', linespacing=1.3)

# ── Title ──────────────────────────────────────────────────────────────────
ax.text(5, 17.4, 'Sample Selection Flowchart', ha='center', va='center',
        fontsize=13, fontweight='bold', color=TXT_DARK,
        fontfamily='DejaVu Serif')

# ── Nodes (center_x=2.3, y descending) ────────────────────────────────────
nodes = [
    (16.2, 'UK Biobank Imaging\nEnhanced Sub-cohort\nn = 502,415',              BOX_MAIN),
    (13.7, 'After excluding all-variable\nmissing records\nn = 49,790',         BOX_MAIN),
    (11.2, 'After excluding missing\nBMI / age / sex\nn = 47,355',             BOX_MAIN),
    ( 8.7, 'After excluding insufficient\ndietary data (< 5 items)\nn = 47,088', BOX_MAIN),
    ( 6.2, 'After excluding out-of-range\nanthropometric values\nn = 47,071',  BOX_MAIN),
    ( 3.4, 'Final Analytic Sample\nn = 47,071',                                BOX_FINAL),
]

x_main = 2.3
for y, txt, col in nodes:
    draw_box(ax, x_main, y, 4.0, 1.1, txt, col, fontsize=9)

# Arrows between nodes
ys = [n[0] for n in nodes]
for i in range(len(ys)-1):
    draw_arrow(ax, x_main, ys[i], ys[i+1])

# Exclusion boxes (right side)
excl = [
    (14.95, 'Excluded: all key variables\nmissing  (n = 452,625)'),
    (12.45, 'Excluded: missing BMI /\nage / sex  (n = 2,435)'),
    ( 9.95, 'Excluded: < 5 dietary\nitems answered  (n = 267)'),
    ( 7.45, 'Excluded: anthropometric\nvalues out of range  (n = 17)'),
]
for y_mid, txt in excl:
    draw_excl_box(ax, x_main + 2.0, y_mid, txt)

# Retention rate label
ax.text(x_main, 2.45, 'Retention rate: 9.4%', ha='center', va='center',
        fontsize=8, color='#1A9850', fontstyle='italic')

plt.tight_layout(pad=0.5)
plt.savefig('/mnt/user-data/outputs/Figure1_Flowchart.tiff',
            dpi=300, bbox_inches='tight', format='tiff')
plt.savefig('/mnt/user-data/outputs/Figure1_Flowchart.pdf',
            bbox_inches='tight', format='pdf')
plt.close()
print("Figure 1 saved.")