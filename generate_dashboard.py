import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.ticker as mticker
from matplotlib.gridspec import GridSpec
import os

os.makedirs("output", exist_ok=True)

# --- Synthetic demo data (mirrors the R script logic) ---
rng = np.random.default_rng(42)
n = 60
dates = pd.date_range("2020-01-01", periods=n, freq="ME")

def cumgrowth(n, mean, std):
    return np.cumprod(1 + rng.normal(mean, std, n))

total_assets          = 1_800_000 * cumgrowth(n, 0.004, 0.003)
loans                 = 1_100_000 * cumgrowth(n, 0.003, 0.004)
deposits              = 900_000   * cumgrowth(n, 0.004, 0.003)
equity                = 200_000   * cumgrowth(n, 0.002, 0.002)
net_interest_income   = 35_000    + np.cumsum(rng.normal(100, 500,  n))
net_fee_income        = 12_000    + np.cumsum(rng.normal( 50, 200,  n))
operating_costs       = 22_000    + np.cumsum(rng.normal( 60, 300,  n))
net_profit            = 15_000    + np.cumsum(rng.normal( 80, 400,  n))
npl_ratio             = np.clip(0.055 + np.cumsum(rng.normal(-0.0003, 0.001, n)), 0.01, None)
coverage_ratio        = np.clip(0.65  + np.cumsum(rng.normal( 0.0002, 0.003, n)), None, 0.99)
car_ratio             = np.clip(0.185 + np.cumsum(rng.normal( 0.0001, 0.002, n)), 0.10, None)
tier1_ratio           = np.clip(0.160 + np.cumsum(rng.normal( 0.0001, 0.002, n)), 0.08, None)
lcr                   = np.clip(1.80  + np.cumsum(rng.normal( 0.001,  0.02,  n)), 1.00, None)
loan_to_deposit       = loans / deposits
roa                   = net_profit / total_assets
roe                   = net_profit / equity
nim                   = net_interest_income / total_assets
cir                   = operating_costs / (net_interest_income + net_fee_income)

df = pd.DataFrame({
    "date": dates,
    "total_assets": total_assets / 1e3,
    "loans":        loans / 1e3,
    "deposits":     deposits / 1e3,
    "net_profit":   net_profit / 1e3,
    "npl_ratio":    npl_ratio,
    "coverage_ratio": coverage_ratio,
    "car_ratio":    car_ratio,
    "tier1_ratio":  tier1_ratio,
    "roa":          roa,
    "roe":          roe,
    "nim":          nim,
    "loan_to_deposit": loan_to_deposit,
    "cir":          cir,
})

# Annual net profit
annual = df.set_index("date").resample("YE")["net_profit"].sum().reset_index()

# --- Plot ---
BLUE   = "#003087"
RED    = "#c8102e"
GREEN  = "#009639"
AMBER  = "#f4a81d"
LGREY  = "#cccccc"

fig = plt.figure(figsize=(18, 14), facecolor="white")
fig.suptitle(
    "Polish Banking Sector — KNF Dashboard",
    fontsize=17, fontweight="bold", y=0.98
)
fig.text(0.5, 0.965,
    "Source: Synthetic demo data (replace with KNF .xlsx) | June 2024",
    ha="center", fontsize=9, color="grey")

gs = GridSpec(3, 3, figure=fig, hspace=0.45, wspace=0.32,
              left=0.06, right=0.97, top=0.94, bottom=0.05)

def style(ax, title, subtitle=""):
    ax.set_title(title, fontweight="bold", fontsize=11, loc="left", pad=6)
    if subtitle:
        ax.set_xlabel(subtitle, labelpad=4, fontsize=8, color="grey")
    ax.spines[["top","right"]].set_visible(False)
    ax.tick_params(labelsize=8)
    ax.grid(axis="y", color=LGREY, linewidth=0.5)
    ax.set_xlim(dates[0], dates[-1])

def pct_fmt(ax):
    ax.yaxis.set_major_formatter(mticker.PercentFormatter(xmax=1, decimals=1))

def bln_fmt(ax):
    ax.yaxis.set_major_formatter(
        mticker.FuncFormatter(lambda x, _: f"{x:,.0f} B"))

# 1. Balance sheet
ax1 = fig.add_subplot(gs[0, 0])
ax1.plot(dates, df.total_assets, color=BLUE,  lw=1.5, label="Total Assets")
ax1.plot(dates, df.loans,        color=RED,   lw=1.5, label="Loans")
ax1.plot(dates, df.deposits,     color=GREEN, lw=1.5, label="Deposits")
bln_fmt(ax1)
ax1.legend(fontsize=7, loc="upper left")
style(ax1, "Balance Sheet (PLN)", "PLN billions")

# 2. Asset quality
ax2 = fig.add_subplot(gs[0, 1])
ax2.plot(dates, df.npl_ratio,      color=RED,   lw=1.5, label="NPL Ratio")
ax2.plot(dates, df.coverage_ratio, color=AMBER, lw=1.5, label="Coverage Ratio")
pct_fmt(ax2)
ax2.legend(fontsize=7, loc="upper left")
style(ax2, "Asset Quality")

# 3. Capital adequacy
ax3 = fig.add_subplot(gs[0, 2])
ax3.plot(dates, df.car_ratio,   color=BLUE,  lw=1.5, label="Total CAR")
ax3.plot(dates, df.tier1_ratio, color=GREEN, lw=1.5, label="Tier 1")
ax3.axhline(0.08, color="grey", lw=0.8, linestyle="--")
ax3.text(dates[1], 0.082, "Min. 8%", fontsize=7, color="grey")
pct_fmt(ax3)
ax3.legend(fontsize=7, loc="upper left")
style(ax3, "Capital Adequacy")

# 4. Profitability
ax4 = fig.add_subplot(gs[1, 0])
ax4.plot(dates, df.roa, color=BLUE, lw=1.5, label="RoA")
ax4.plot(dates, df.roe, color=RED,  lw=1.5, label="RoE")
pct_fmt(ax4)
ax4.legend(fontsize=7, loc="upper left")
style(ax4, "Profitability (RoA / RoE)")

# 5. Annual net profit bar
ax5 = fig.add_subplot(gs[1, 1])
colors = [GREEN if v >= 0 else RED for v in annual.net_profit]
ax5.bar(annual.date.dt.year, annual.net_profit, color=colors, width=0.6)
ax5.yaxis.set_major_formatter(
    mticker.FuncFormatter(lambda x, _: f"{x:,.0f} B"))
ax5.spines[["top","right"]].set_visible(False)
ax5.tick_params(labelsize=8)
ax5.grid(axis="y", color=LGREY, linewidth=0.5)
ax5.set_title("Annual Net Profit", fontweight="bold", fontsize=11, loc="left", pad=6)
ax5.set_xlabel("PLN billions", labelpad=4, fontsize=8, color="grey")

# 6. NIM
ax6 = fig.add_subplot(gs[1, 2])
ax6.plot(dates, df.nim, color=BLUE, lw=1.5)
pct_fmt(ax6)
style(ax6, "Net Interest Margin (NIM)")

# 7. Loan-to-deposit
ax7 = fig.add_subplot(gs[2, 0])
ax7.plot(dates, df.loan_to_deposit, color=AMBER, lw=1.5)
ax7.axhline(1.0, color="grey", lw=0.8, linestyle="--")
ax7.text(dates[1], 1.005, "100%", fontsize=7, color="grey")
pct_fmt(ax7)
style(ax7, "Loan-to-Deposit Ratio")

# 8. Cost-to-income
ax8 = fig.add_subplot(gs[2, 1])
ax8.plot(dates, df.cir, color=BLUE, lw=1.5)
ax8.axhline(0.60, color="grey", lw=0.8, linestyle="--")
ax8.text(dates[1], 0.605, "60% benchmark", fontsize=7, color="grey")
pct_fmt(ax8)
style(ax8, "Cost-to-Income Ratio")

# 9. LCR placeholder (text panel)
ax9 = fig.add_subplot(gs[2, 2])
latest = df.iloc[-1]
metrics = [
    ("Total Assets",  f"{latest.total_assets:,.0f} B PLN"),
    ("NPL Ratio",     f"{latest.npl_ratio:.2%}"),
    ("CAR",           f"{latest.car_ratio:.2%}"),
    ("RoA",           f"{latest.roa:.2%}"),
    ("RoE",           f"{latest.roe:.2%}"),
    ("NIM",           f"{latest.nim:.2%}"),
    ("LDR",           f"{latest.loan_to_deposit:.2%}"),
    ("Cost/Income",   f"{latest.cir:.2%}"),
]
ax9.axis("off")
ax9.set_title("Latest Snapshot", fontweight="bold", fontsize=11, loc="left", pad=6)
for i, (label, value) in enumerate(metrics):
    y = 0.92 - i * 0.115
    ax9.text(0.02, y, label, transform=ax9.transAxes, fontsize=9, color="grey")
    ax9.text(0.98, y, value, transform=ax9.transAxes, fontsize=9,
             fontweight="bold", ha="right", color=BLUE)

out = "output/knf_banking_dashboard.png"
fig.savefig(out, dpi=150, bbox_inches="tight")
print(f"Saved: {out}")
