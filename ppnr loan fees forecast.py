"""
PPNR Loan Fees - Champion models (MDD Section 3.5.2 + 3.5.4)
Re-train on history up to 2025Q4 and forecast 2026Q1-2028Q1 under Moody's Baseline and S4.

Model 1  Mortgage Fees (3.5.2, Model 101)
    NIR_Loan_Mtg_r_3 = NIR_Loan_Mtg / NIR_Loan_Mtg(t-1) - 1
                     ~ T10Y_QoQ (absolute diff) + MtgOrig14_Tot_NSA_QoQ (pct growth)
    Forecast: Mtg_t = Mtg_(t-1) * (1 + r3_hat)

Model 2  Non-mortgage Loan Fees (3.5.4, Model 449)
    NIR_Loan_Oth_r = NIR_Loan_Oth / Bal_Loan_Oth
                   ~ CPPI_QoQ_L3 (pct growth, lag 1Q) + SP500_QoQ_L3 (pct growth, lag 1Q)
                     + UR_NSA_QoQ (absolute diff)
    Forecast: Oth_t = flat Bal_Loan_Oth * r_hat

Input: Excel sheet laid out like Sheet3:
    Mnemonic: | NIR_Loan_Mtg | NIR_Loan_Oth | MtgOrig14_Tot_NSA_B | MtgOrig14_Tot_NSA_S4 |
    T10Y_S4 | T10Y_B | SP500_S4 | SP500_B | UR_NSA_S4 | UR_NSA_B | CPPI_B | CPPI_S4 | Bal_Loan_Oth
Requires: pandas, numpy, statsmodels, openpyxl
"""
import numpy as np
import pandas as pd
import statsmodels.api as sm

# ------------------------------------------------------------------ settings
INPUT_FILE   = "PPNR_Loan_Fees_data.xlsx"   # <- change to your file
SHEET        = "Sheet3"
OUTPUT_FILE  = "PPNR_Loan_Fees_forecast.xlsx"

TRAIN_END    = "2025-12-31"                 # last training quarter (CP)
FCST_START   = "2026-03-31"
FCST_END     = "2028-03-31"
TRAIN_SCEN   = "B"                          # history columns used for training (B vintage reproduces MDD)

SMOOTH_COVID_UR = True                      # MDD 4.4: UR during COVID replaced by forward average
COVID_START, COVID_END = "2020-06-30", "2023-03-31"   # Apr 2020 - May 2023, quarterly approximation
COVID_WINDOW = 4                            # current + next 3 quarters (~ current + next 11 months)

OUTLIER_ADJ = {"2024-12-31": 2_433_113}     # MDD 4.2: Loan swap fee one-off removed from NIR_Loan_Oth
FLAT_BAL_DATE = "2025-12-31"                # MDD text says Dec 2025 (MDD numbers actually imply Sep 2025)

MDD_COEF = {
    "mtg": {"const": 0.03314142, "T10Y_QoQ": -0.402563236, "MtgOrig14_Tot_NSA_QoQ": 0.413898012},
    "oth": {"const": 0.000220157, "CPPI_QoQ_L3": 0.001663289, "SP500_QoQ_L3": 0.000164725,
            "UR_NSA_QoQ": -9.08825e-06},
}

# ------------------------------------------------------------------ load
raw = pd.read_excel(INPUT_FILE, sheet_name=SHEET)
raw = raw.rename(columns={raw.columns[0]: "date"})
raw["date"] = pd.to_datetime(raw["date"])
raw = raw.set_index("date").sort_index()


def macro(scen: str) -> pd.DataFrame:
    """Macro series for one scenario (B or S4) with MDD transformations."""
    m = pd.DataFrame(index=raw.index)
    m["MtgOrig"] = raw[f"MtgOrig14_Tot_NSA_{scen}"]
    m["T10Y"]    = raw[f"T10Y_{scen}"]
    m["SP500"]   = raw[f"SP500_{scen}"]
    m["UR"]      = raw[f"UR_NSA_{scen}"].copy()
    m["CPPI"]    = raw[f"CPPI_{scen}"]

    if SMOOTH_COVID_UR:
        ur = m["UR"].copy()
        fwd = ur[::-1].rolling(COVID_WINDOW, min_periods=1).mean()[::-1]
        mask = (m.index >= COVID_START) & (m.index <= COVID_END)
        m.loc[mask, "UR"] = fwd[mask]

    m["T10Y_QoQ"]              = m["T10Y"].diff()                 # absolute change (rate)
    m["MtgOrig14_Tot_NSA_QoQ"] = m["MtgOrig"].pct_change()        # relative growth (volume)
    m["CPPI_QoQ_L3"]           = m["CPPI"].pct_change().shift(1)  # relative growth, lag 1Q
    m["SP500_QoQ_L3"]          = m["SP500"].pct_change().shift(1) # relative growth, lag 1Q
    m["UR_NSA_QoQ"]            = m["UR"].diff()                   # absolute change (rate)
    return m


# ------------------------------------------------------------------ dependent variables
y = pd.DataFrame(index=raw.index)
y["NIR_Loan_Mtg"] = raw["NIR_Loan_Mtg"]
y["NIR_Loan_Oth"] = raw["NIR_Loan_Oth"].copy()
for d, amt in OUTLIER_ADJ.items():
    y.loc[pd.Timestamp(d), "NIR_Loan_Oth"] -= amt
y["Bal_Loan_Oth"]     = raw["Bal_Loan_Oth"]
y["NIR_Loan_Mtg_r_3"] = y["NIR_Loan_Mtg"].pct_change()
y["NIR_Loan_Oth_r"]   = y["NIR_Loan_Oth"] / y["Bal_Loan_Oth"]

# ------------------------------------------------------------------ train
hist = pd.concat([y, macro(TRAIN_SCEN)], axis=1).loc[:TRAIN_END]

SPEC = {
    "mtg": ("NIR_Loan_Mtg_r_3", ["T10Y_QoQ", "MtgOrig14_Tot_NSA_QoQ"]),
    "oth": ("NIR_Loan_Oth_r",   ["CPPI_QoQ_L3", "SP500_QoQ_L3", "UR_NSA_QoQ"]),
}
fits, coef_rows = {}, []
for key, (dep, xs) in SPEC.items():
    data = hist[[dep] + xs].dropna()
    res = sm.OLS(data[dep], sm.add_constant(data[xs])).fit()
    fits[key] = res
    print(f"\n=== {key}: {dep}  (n={int(res.nobs)}, {data.index[0].date()} to {data.index[-1].date()}) ===")
    print(res.summary().tables[1])
    print(f"R2={res.rsquared:.4f}  AdjR2={res.rsquared_adj:.4f}")
    for v in res.params.index:
        coef_rows.append([key, dep, v, res.params[v], res.pvalues[v], MDD_COEF[key][v]])
coef = pd.DataFrame(coef_rows, columns=["model", "dependent", "variable", "estimate", "p_value", "MDD_estimate"])
coef["diff_vs_MDD_%"] = (coef["estimate"] / coef["MDD_estimate"] - 1) * 100
print("\n", coef.round(8).to_string(index=False))

# ------------------------------------------------------------------ forecast
flat_bal = y.loc[FLAT_BAL_DATE, "Bal_Loan_Oth"]
mtg_cp   = y.loc[TRAIN_END, "NIR_Loan_Mtg"]
out = []
for scen, name in [("B", "Baseline"), ("S4", "S4")]:
    m = macro(scen).loc[FCST_START:FCST_END]
    r3   = fits["mtg"].predict(sm.add_constant(m[SPEC["mtg"][1]], has_constant="add"))
    roth = fits["oth"].predict(sm.add_constant(m[SPEC["oth"][1]], has_constant="add"))
    mtg  = mtg_cp * (1 + r3).cumprod()
    oth  = flat_bal * roth
    out.append(pd.DataFrame({"scenario": name, "date": m.index, "NIR_Loan_Mtg_r_3": r3.values,
                             "Mortgage_Fees": mtg.values, "NIR_Loan_Oth_r": roth.values,
                             "Non_Mortgage_Loan_Fees": oth.values,
                             "Loan_Fees_split": (mtg + oth).values}))
fc = pd.concat(out, ignore_index=True)
totals = fc.groupby("scenario")[["Mortgage_Fees", "Non_Mortgage_Loan_Fees", "Loan_Fees_split"]].sum()

pd.options.display.float_format = "{:,.0f}".format
for name in ["Baseline", "S4"]:
    print(f"\n--- {name} ---")
    print(fc[fc.scenario == name][["date", "Mortgage_Fees", "Non_Mortgage_Loan_Fees", "Loan_Fees_split"]]
          .to_string(index=False))
print("\n9-quarter totals\n", totals)
print(f"\nFlat Bal_Loan_Oth used: {flat_bal:,.0f} ({FLAT_BAL_DATE});  Mortgage CP: {mtg_cp:,.2f}")

# ------------------------------------------------------------------ export
with pd.ExcelWriter(OUTPUT_FILE) as w:
    fc.to_excel(w, sheet_name="forecast", index=False)
    totals.to_excel(w, sheet_name="9Q_totals")
    coef.to_excel(w, sheet_name="coefficients", index=False)
    hist.to_excel(w, sheet_name="training_data")
print(f"\nSaved to {OUTPUT_FILE}")
