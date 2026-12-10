"""SI section 7: temperature equivalence of CO2 emissions and net-negative removals.

Regenerates SI Figures S12, S14, S15 and S16, Table S1 and the numbers quoted in SI
section 7 (94 of 97 C1 scenarios, 841 FaIR members, 79,054 runs, r > 0.85 for every
member and > 0.97 for 823, TCREdown/TCREup 1.05 [0.76 to 1.25], ZEC -0.02 [-0.10, 0.10]).

Source: this is the analysis in notebooks/gregory-tcre-zec.ipynb of
github.com/chrisroadmap/empirical-zec (C. Smith, MIT licence), at commit
ab10c88be60994144d90b164b9e8f165e90a7dd2 ("Merge pull request #2 from chrisroadmap/setu",
8 Oct 2024), the version that made the SI figures (the published Figure S16 has no 0.5:1
line, which a later commit added). The cells that produce the published quantities are
kept in order; exploratory histograms are dropped; figures are written here instead of
../plots, without the repository's Arial style file. Computation is unchanged.

Inputs (Data/raw/removal_efficacy/, fetched by Code/00_download_inputs.py from the same commit):
  co2_emissions_c1.npy      CO2 emissions (GtCO2/yr) 1995-2100 for the 97 AR6 C1 scenarios,
                            built by that repo's notebooks/run-fair.ipynb from the AR6
                            database (infilled CO2, AFOLU + fossil)
  historical_emissions.csv  1750-1994 CO2 (RCMIP/AR6 history used by that repo)
  calibrated_constrained_parameters_1.4.1.csv, species_configs_properties_1.4.1.csv
                            FaIR calibration v1.4.1 (841 members)
  flat10_key-metrics_fair2.1.3_cal1.4.1.csv
                            flat10-MIP metrics for the same ensemble (chrisroadmap/flat10)

Run from the repository root with the FaIR environment (Code/requirements-fair.txt):
  python Code/07_run_removal_efficacy_si7.py
Writes Manuscript/Figures/figS12, figS14, figS15 and figS16 (.png) and
Manuscript/Tables/tableS1_removal_efficacy.csv (one row per quoted number, Table S1 included).
"""
import logging
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib as mpl
import matplotlib.pyplot as pl
import numpy as np
import pandas as pd
from fair import FAIR
from fair.interface import initialise
from scipy.stats import linregress

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "Data" / "raw" / "removal_efficacy"
FIG = ROOT / "Manuscript" / "Figures"
OUT = ROOT / "Manuscript" / "Tables" / "tableS1_removal_efficacy.csv"
FIG.mkdir(parents=True, exist_ok=True)
OUT.parent.mkdir(parents=True, exist_ok=True)

logging.getLogger("fair").setLevel(logging.CRITICAL)
pl.rcParams.update({
    "figure.figsize": (3.543, 3.543), "font.size": 7, "figure.dpi": 150,
    "xtick.direction": "in", "ytick.direction": "in", "xtick.minor.visible": True,
    "ytick.minor.visible": True, "xtick.top": True, "ytick.right": True,
})

# Emissions: C1 scenarios from 1995; drop the three that do not reach net zero by 2100
emis_future = np.load(DATA / "co2_emissions_c1.npy")
n_c1 = emis_future.shape[1]
emis_future = emis_future[:, emis_future[-1, :] < 0]
n_scen = emis_future.shape[1]

emis = np.ones((351, n_scen)) * np.nan
df_hist = pd.read_csv(DATA / "historical_emissions.csv")
emis_hist = (
    df_hist.loc[df_hist["Variable"] == "Emissions|CO2|MAGICC AFOLU", "1750":"1994"].values
    + df_hist.loc[df_hist["Variable"] == "Emissions|CO2|MAGICC Fossil and Industrial", "1750":"1994"].values
).squeeze() / 1000
emis[:245, :] = emis_hist[:, None]
emis[245:, :] = emis_future

first_negative_year = np.argmin(emis > 0, axis=0)
cumulative_positive_1750_to_nz = np.ones(n_scen) * np.nan
cumulative_negative_nz_to_2100 = np.ones(n_scen) * np.nan
for i, year in enumerate(first_negative_year):
    cumulative_positive_1750_to_nz[i] = np.cumsum(emis[:year, i])[-1] / 1000
    cumulative_negative_nz_to_2100[i] = np.cumsum(emis[year:, i])[-1] / 1000

# FaIR, CO2 only (CH4 and N2O held at pre-industrial concentrations)
f = FAIR()
f.define_scenarios(np.arange(n_scen))
df_configs = pd.read_csv(DATA / "calibrated_constrained_parameters_1.4.1.csv", index_col=0)
configs = df_configs.index
n_conf = len(configs)
f.define_configs(configs)
ghg = {"greenhouse_gas": True, "aerosol_chemistry_from_emissions": False,
       "aerosol_chemistry_from_concentration": False}
f.define_species(["CO2", "CH4", "N2O"], {
    "CO2": {"type": "co2", "input_mode": "emissions", **ghg},
    "CH4": {"type": "ch4", "input_mode": "concentration", **ghg},
    "N2O": {"type": "n2o", "input_mode": "concentration", **ghg},
})
f.define_time(1750, 2101, 1)
f.allocate()
f.concentration.loc[dict(specie="CH4")] = 729.2
f.concentration.loc[dict(specie="N2O")] = 270.1
f.emissions.loc[dict(specie="CO2")] = emis[..., None]
f.fill_species_configs(str(DATA / "species_configs_properties_1.4.1.csv"))
f.override_defaults(str(DATA / "calibrated_constrained_parameters_1.4.1.csv"))
initialise(f.concentration, f.species_configs["baseline_concentration"])
initialise(f.forcing, 0)
initialise(f.temperature, 0)
initialise(f.cumulative_emissions, 0)
initialise(f.airborne_emissions, 0)
initialise(f.ocean_heat_content_change, 0)
f.run()

temp_nz_to_2100 = np.ones((n_scen, n_conf)) * np.nan
temp_1750_to_nz = np.ones((n_scen, n_conf)) * np.nan
for i in range(n_scen):
    t_nz = f.temperature.sel(layer=0, scenario=i, timebounds=1750 + first_negative_year[i])
    temp_nz_to_2100[i, :] = (f.temperature.sel(layer=0, scenario=i, timebounds=2101) - t_nz).values
    temp_1750_to_nz[i, :] = (t_nz - f.temperature.sel(layer=0, scenario=i, timebounds=1750)).values

tcre_up_at_net_zero = temp_1750_to_nz / cumulative_positive_1750_to_nz[:, None]
tcre_up = np.mean(tcre_up_at_net_zero, axis=0)  # TCREup per member, K/TtCO2

sl_down_nz = np.zeros(n_conf)
ic_down_nz = np.zeros(n_conf)
r_down_nz = np.zeros(n_conf)
for i in range(n_conf):
    lr = linregress(cumulative_negative_nz_to_2100, temp_nz_to_2100[:, i])
    sl_down_nz[i], ic_down_nz[i], r_down_nz[i] = lr.slope, lr.intercept, lr.rvalue

cmap = mpl.colormaps["plasma"]
colour = (tcre_up * np.ones((n_scen, 1))).reshape(n_conf * n_scen).T
cbar = r"TCRE$_{\mathrm{up}}$ (K (TtCO$_2$)$^{-1}$)"

# S12: warming at net zero
fig, ax = pl.subplots(figsize=(11 / 2.54, 9 / 2.54))
sc = ax.scatter((cumulative_positive_1750_to_nz[:, None] * np.ones((1, n_conf))).reshape(-1),
                temp_1750_to_nz.reshape(-1), c=colour, s=4, cmap=cmap,
                vmin=tcre_up.min(), vmax=tcre_up.max())
fig.colorbar(sc, ax=ax, label=cbar)
ax.set_title("Cumulative CO$_2$ emissions v warming at net zero")
ax.set_xlabel("cumulative emissions, 1750 to net zero (TtCO$_2$)")
ax.set_ylabel("temperature, 1750 to year of net zero (K)")
fig.tight_layout()
fig.savefig(FIG / "figS12_warming_at_net_zero.png")
pl.close(fig)

# S14: cooling after net zero
fig, ax = pl.subplots(figsize=(11 / 2.54, 9 / 2.54))
sc = ax.scatter((cumulative_negative_nz_to_2100[:, None] * np.ones((1, n_conf))).reshape(-1),
                temp_nz_to_2100.reshape(-1), c=colour, s=4, cmap=cmap,
                vmin=tcre_up.min(), vmax=tcre_up.max())
ax.axvline(0, color="k", ls=":", lw=0.5)
fig.colorbar(sc, ax=ax, label=cbar)
ax.set_title("Cumulative CO$_2$ emissions v warming after net zero")
ax.set_xlabel("cumulative removal (net zero to 2100, TtCO$_2$)")
ax.set_ylabel("temperature, year of net zero to 2100 (K)")
fig.tight_layout()
fig.savefig(FIG / "figS14_cooling_after_net_zero.png")
pl.close(fig)

# S15: TCREup v TCREdown
fig, ax = pl.subplots(figsize=(11 / 2.54, 9 / 2.54))
sc = ax.scatter(tcre_up, sl_down_nz, c=tcre_up, s=4, cmap=cmap, vmin=tcre_up.min(), vmax=tcre_up.max())
ax.plot((0, 0.8), (0, 0.6), ls=":", color="k")
ax.plot((0, 0.8), (0, 0.8), ls="--", color="k")
ax.plot((0, 0.8), (0, 1), ls=":", color="k")
ax.text(0.69, 0.69, "1:1", rotation=45, size=8, backgroundcolor="w", ha="center", va="center")
ax.text(0.55, 0.55 * 1.25, "1.25:1", rotation=np.degrees(np.arctan(5 / 4)), size=8, backgroundcolor="w", ha="center", va="center")
ax.text(0.7, 0.7 * 0.75, "0.75:1", rotation=np.degrees(np.arctan(3 / 4)), size=8, backgroundcolor="w", ha="center", va="center")
ax.set_title(r"TCRE$_{\mathrm{up}}$ v TCRE$_{\mathrm{down}}$")
ax.set_xlabel(r"TCRE$_{\mathrm{up}}$ (K (TtCO$_2$)$^{-1}$)")
ax.set_ylabel(r"TCRE$_{\mathrm{down}}$ (K (TtCO$_2$)$^{-1}$)")
ax.set_xlim(0.2, 0.75)
ax.set_ylim(0.2, 0.75)
fig.colorbar(sc, ax=ax, label=cbar)
ax.text(0.22, 0.73, "Removals more effective\nthan emissions", ha="left", va="top", color="b")
ax.text(0.73, 0.22, "Removals less effective\nthan emissions", ha="right", va="bottom", color="r")
grid = np.arange(0.2, 0.8, 0.05)
ax.fill_between(grid, 0, grid, color="r", alpha=0.1)
ax.fill_between(grid, grid, 1, color="b", alpha=0.1)
fig.tight_layout()
fig.savefig(FIG / "figS15_tcre_up_tcre_down.png")
pl.close(fig)

# S16: regression ZEC v flat10-MIP ZEC50
flat10_df = pd.read_csv(DATA / "flat10_key-metrics_fair2.1.3_cal1.4.1.csv")
fig, ax = pl.subplots()
ax.scatter(flat10_df.zec50, ic_down_nz)
ax.plot((-0.3, 0.7), (-0.3, 0.7), ls="--", color="k")
ax.set_xlim(-0.3, 0.7)
ax.set_ylim(-0.3, 0.7)
ax.set_xlabel("ZEC$_{50}$, flat10-MIP")
ax.set_ylabel("ZEC, regression method")
ax.set_title("Comparison of ZEC estimates from FaIR")
ax.text(0.6, 0.6, "1:1", rotation=45, size=8, backgroundcolor="w", ha="center", va="center")
fig.savefig(FIG / "figS16_zec_comparison.png")
pl.close(fig)

# Quoted numbers and Table S1 (K per TtC = K per TtCO2 x 3.664)
tcre_down_flat10 = (flat10_df.tr0 - (flat10_df.tcre + flat10_df.tr1000)) / -1
rows = [
    ("C1 scenarios in input", n_c1, None, None),
    ("C1 scenarios reaching net zero by 2100", n_scen, None, None),
    ("FaIR ensemble members", n_conf, None, None),
    ("total runs", n_scen * n_conf, None, None),
    ("members with r > 0.85", int((r_down_nz > 0.85).sum()), None, None),
    ("members with r > 0.97", int((r_down_nz > 0.97).sum()), None, None),
]
def pct(name, x):
    p5, p50, p95 = np.percentile(x, (5, 50, 95))
    rows.append((name, p50, p5, p95))
pct("Table S1 C1 regression: ZEC, K", ic_down_nz)
pct("Table S1 C1 regression: TCREup, K/TtC", tcre_up * 3.664)
pct("Table S1 C1 regression: TCREdown, K/TtC", sl_down_nz * 3.664)
pct("Table S1 C1 regression: TCREdown/TCREup", sl_down_nz / tcre_up)
pct("Table S1 flat10-MIP: ZEC50, K", flat10_df.zec50)
pct("Table S1 flat10-MIP: TCRE, K/TtC", flat10_df.tcre)
pct("Table S1 flat10-MIP: TCREdown, K/TtC", tcre_down_flat10)
pct("Table S1 flat10-MIP: TCREdown/TCRE", tcre_down_flat10 / flat10_df.tcre)
out = pd.DataFrame(rows, columns=["quantity", "value_or_median", "p5", "p95"])

# Values printed in SI Appendix section 7 and Table S1 (median, p5, p95)
published = {
    "C1 scenarios in input": (97, None, None),
    "C1 scenarios reaching net zero by 2100": (94, None, None),
    "FaIR ensemble members": (841, None, None),
    "total runs": (79054, None, None),
    "members with r > 0.85": (841, None, None),
    "members with r > 0.97": (823, None, None),
    "Table S1 C1 regression: ZEC, K": (-0.02, -0.10, 0.10),
    "Table S1 C1 regression: TCREup, K/TtC": (1.49, 1.08, 2.09),
    "Table S1 C1 regression: TCREdown, K/TtC": (1.54, 1.14, 2.02),
    "Table S1 C1 regression: TCREdown/TCREup": (1.05, 0.76, 1.25),
    "Table S1 flat10-MIP: ZEC50, K": (-0.02, -0.15, 0.20),
    "Table S1 flat10-MIP: TCRE, K/TtC": (1.46, 1.07, 1.94),
    "Table S1 flat10-MIP: TCREdown, K/TtC": (1.52, 1.08, 2.16),
    "Table S1 flat10-MIP: TCREdown/TCRE": (1.04, 0.96, 1.15),
}
for j, col in enumerate(["value_or_median", "p5", "p95"]):
    out[f"published_{col}"] = [published[q][j] for q in out.quantity]
# Published values are given to two decimals; the flat10 TCRE and TCREdown p95 are
# truncated rather than rounded (1.949 -> 1.94, 2.169 -> 2.16), so allow 0.01.
diff = np.abs(out[["value_or_median", "p5", "p95"]].values.astype(float)
              - out[["published_value_or_median", "published_p5", "published_p95"]].values.astype(float))
out["matches_published"] = np.all(np.isnan(diff) | (diff < 0.01), axis=1)
out.to_csv(OUT, index=False)
print(out.to_string(index=False))
print("all match published:", bool(out.matches_published.all()))
