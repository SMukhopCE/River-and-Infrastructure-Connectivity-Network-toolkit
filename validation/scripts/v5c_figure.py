"""Task 5 figure: change in main-basin DCI_p when each of the 10 largest-drainage dams is removed."""
from common import *
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
L = pd.read_csv(os.path.join(RES, "v5_sensitivity_leave_one_out.csv"))
BG, INK, INK2, MUTED = "#FAF9F6", "#0b0b0b", "#52514e", "#898781"
C = {0.0: "#2a78d6", 0.5: "#eb6834"}
plt.rcParams.update({"font.family": "sans-serif", "font.size": 10})
fig, axes = plt.subplots(1, 2, figsize=(11, 4.6), facecolor=BG, sharey=True)
order = L[L.passability == 0].sort_values("drainage_km2", ascending=True)
labels = [n.split(" ", 1)[1].title() for n in order.name]
y = np.arange(len(order))
for ax, col, title in zip(axes, ["dDCI_p", "dDCI_d"], ["Change in DCI_p (whole-network connectivity)", "Change in DCI_d (connectivity to the outlet)"]):
    ax.set_facecolor(BG)
    for k, p in enumerate([0.0, 0.5]):
        v = L[L.passability == p].set_index("removed_dam").loc[order.removed_dam, col].values
        ax.barh(y + (k - 0.5) * 0.38, v, height=0.34, color=C[p], label=f"passability {p:g} (each direction)", zorder=2)
        for yi, vi in zip(y + (k - 0.5) * 0.38, v):
            if vi > 0.05:
                ax.text(vi + 0.15, yi, f"{vi:.1f}", va="center", fontsize=10, color=INK2)
    ax.set_title(title, loc="left", fontsize=11, color=INK)
    ax.axvline(0, color=MUTED, lw=0.8)
    for s in ["top", "right"]: ax.spines[s].set_visible(False)
    for s in ["left", "bottom"]: ax.spines[s].set_color(MUTED)
    ax.tick_params(colors=INK2, labelsize=10)
    ax.grid(True, axis="x", color="#e6e4df", lw=0.6, zorder=0)
    ax.set_xlabel("DCI points gained when the dam is removed", color=INK2, fontsize=10.5)
axes[0].set_yticks(y, labels)
axes[1].legend(frameon=False, fontsize=10, loc="center right", labelcolor=INK2)
base = pd.read_csv(os.path.join(RES, "v5_dci_by_basin.csv"))
b = base[base.TERMINALPA == 720000024].set_index("passability")
fig.suptitle(f"Leave-one-out sensitivity, main Colorado basin: ten dams with the largest drainage area\n"
             f"Baseline DCI_p = {b.at[0.0,'DCI_p']:.1f} (p = 0) and {b.at[0.5,'DCI_p']:.1f} (p = 0.5); DCI_d = {b.at[0.0,'DCI_d']:.2f} and {b.at[0.5,'DCI_d']:.1f}",
             x=0.01, ha="left", fontsize=11.5, color=INK)
fig.tight_layout()
fig.savefig(os.path.join(RES, "v5_dci_leave_one_out.png"), dpi=200, facecolor=BG)
print("ok")
