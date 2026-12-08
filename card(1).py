"""
Card forecast -> result/forecast.xlsx, sheet "Card"
(other sheets are not touched)

Revenue history is read from Data/card.xlsx (sheets commercial, consumer,
merchant). All column names, coefficients and settings are read from
model/card.xlsx, one sheet per component:
    General      Total Label, Decimal Places, Moody Date Column
    Commercial   Parameter / Value (incl. labels and overlay), Model / Term / Coefficient,
                 Variable / Baseline Column / Stress Column / Frequency
    Consumer     same layout
    Merchant     same layout + Interpolation Start / Interpolation End
    Debit        Label, Baseline, Stress (quarterly, USD)
Macro paths are read from the Monthly (or Quarterly) sheet of model/Moodys.xlsx.
Historical macro values come from the Baseline column; the forecast months use
the Baseline column for Baseline and the Stress column for Stress.

Models (monthly, recursive; t = forecast month):

  Commercial (revenue = sum of the Revenue Columns)
    LongRun(t)  = Long.Intercept + Long.CPI * CPI(t)
    Overlay(t)  = 0 before Overlay Start;
                  Overlay Intercept + Overlay Slope * (months since Start + 1)
                  from Start to End; Overlay Held Value after End
    EC(t)       = 100 * (Rev(t) - LongRun(t)) / LongRun(t) - Overlay(t)
    Growth(t)   = 100 * (Rev(t) / Rev(t-12) - 1) in history
    Growth(t)   = Short.Intercept
                  + EC Lag 12            * EC(t-12)
                  + Growth Lag 1         * Growth(t-1)
                  + Growth Lag 6         * Growth(t-6)
                  + Profits Growth Lag 2 * 100 * (Profits(t-2) / Profits(t-14) - 1)
    Rev(t)      = Rev(t-12) * (1 + Growth(t) / 100)
    Before Overlay: the same recursion with Overlay(t) = 0 throughout.
    After Overlay:  Overlay(t) as above (held at Overlay Held Value in the forecast).

  Consumer
    LogChg(t)   = 100 * (ln Rev(t) - ln Rev(t-1)) in history
    RetailMA3   = mean over k = 0, 1, 2 of 100 * (Retail(t-k) / Retail(t-k-1) - 1)
    LogChg(t)   = Intercept
                  + Log Change Lag 1 * LogChg(t-1)
                  + Log Change Lag 2 * LogChg(t-2)
                  + January * [month is January]
                  + December * [month is December]
                  + Retail Sales Change MA3 * RetailMA3
    Rev(t)      = Rev(t-1) * exp(LogChg(t) / 100)

  Merchant (history interpolated between each Start and End, unless already adjusted)
    LongRun(t)  = Long.Intercept + Long.Food Services Sales * FoodSales(t)
                  + Long.Employment * Employment(t)
    Change(t)   = Short.Intercept
                  + EC Lag 1     * (Rev(t-1) - LongRun(t-1))
                  + Change Lag 1 * (Rev(t-1) - Rev(t-2))
                  + Food Services Sales Change Lag 1 * (FoodSales(t-1) - FoodSales(t-2))
    Rev(t)      = Rev(t-1) + Change(t)

  Debit (flat, quarterly USD)
    Baseline(q) = Baseline
    Stress(q)   = Stress

  Output rows: Commercial Before Overlay, Commercial After Overlay, Consumer,
  Merchant, Debit (monthly revenue * To USD, summed to quarters).
  Card Total = Excel SUM of Commercial After Overlay, Consumer, Merchant and
  Debit; Commercial Before Overlay is shown but not added to the total.
  Numbers are shown as 123,123,123.
"""

import math
from pathlib import Path

import numpy as np
import pandas as pd
from openpyxl import Workbook, load_workbook
from openpyxl.utils import get_column_letter

# ==================================================
# FILES / SHEETS / QUARTERS (fixed)
# ==================================================

BASE_DIR = Path(__file__).resolve().parent.parent
MODEL_DIR = BASE_DIR / "model"
MODEL_FILE = MODEL_DIR / "card.xlsx"
DATA_FILE = BASE_DIR / "Data" / "card.xlsx"
OUTPUT_FILE = BASE_DIR / "result" / "forecast.xlsx"
MOODY_FILE_PREFIX = "moody"

GENERAL_SHEET = "General"
COMMERCIAL_SHEET = "Commercial"
CONSUMER_SHEET = "Consumer"
MERCHANT_SHEET = "Merchant"
DEBIT_SHEET = "Debit"
COMMERCIAL_DATA_SHEET = "commercial"
CONSUMER_DATA_SHEET = "consumer"
MERCHANT_DATA_SHEET = "merchant"
MOODY_MONTHLY_SHEET = "Monthly"
MOODY_QUARTERLY_SHEET = "Quarterly"
OUTPUT_SHEET = "Card"

QUARTERS = pd.period_range("2026Q1", "2028Q1", freq="Q-DEC")
HORIZON = pd.period_range(
    QUARTERS[0].asfreq("M", "start"), QUARTERS[-1].asfreq("M", "end"), freq="M"
)
ORIGIN = HORIZON[0] - 1
SCENARIOS = ("Baseline", "Stress")


# ==================================================
# HELPERS
# ==================================================

def norm(text):
    return " ".join(str(text).split()).casefold()


def number_format(decimals):
    return "#,##0" if decimals <= 0 else "#,##0." + "0" * decimals


def find_column(df, expected_name):
    return {norm(c): c for c in df.columns}[norm(expected_name)]


def read_sheet(file, sheet_name):
    actual = {norm(s): s for s in pd.ExcelFile(file, engine="openpyxl").sheet_names}[
        norm(sheet_name)
    ]
    df = pd.read_excel(file, sheet_name=actual, engine="openpyxl")
    df.columns = [str(c).strip() for c in df.columns]
    return df


def read_table(file, sheet, first_column):
    """Columns from first_column up to the next blank header, rows with a key."""
    df = pd.read_excel(file, sheet_name=sheet, engine="openpyxl")
    names = [str(c).strip() for c in df.columns]
    start = [norm(n) for n in names].index(norm(first_column))
    end = start
    while end < len(names) and not names[end].startswith("Unnamed:"):
        end += 1
    block = df.iloc[:, start:end].copy()
    block.columns = names[start:end]
    return block.dropna(subset=[names[start]]).reset_index(drop=True)


def to_month(value):
    """'2025-12' / YYYYMM / '12/31/2025' / a date -> monthly Period."""
    if pd.isna(value):
        return None
    if isinstance(value, pd.Timestamp):
        return value.to_period("M")
    text = str(value).strip()
    if text.endswith(".0"):
        text = text[:-2]
    if text.isdigit() and len(text) == 6 and 1 <= int(text[4:]) <= 12:
        return pd.Period(year=int(text[:4]), month=int(text[4:]), freq="M")
    parsed = pd.to_datetime(text, errors="coerce")
    return None if pd.isna(parsed) else parsed.to_period("M")


def to_quarter(value):
    if pd.isna(value):
        return None
    if isinstance(value, pd.Timestamp):
        return value.to_period("Q-DEC")
    text = str(value).strip().upper().replace(" ", "")
    if len(text) == 6 and text[:4].isdigit() and text[4] == "Q" and text[5] in "1234":
        return pd.Period(text, freq="Q-DEC")
    parsed = pd.to_datetime(value, errors="coerce")
    return None if pd.isna(parsed) else parsed.to_period("Q-DEC")


def find_moody_file():
    """Moodys.xlsx in model/ or the project folder; else any Moody*.xlsx."""
    candidates = []
    for folder in (MODEL_DIR, BASE_DIR):
        if folder.exists():
            for f in sorted(folder.iterdir()):
                name = f.name.strip().lower()
                if (
                    name.endswith(".xlsx")
                    and name.startswith(MOODY_FILE_PREFIX)
                    and not name.startswith("~$")
                ):
                    candidates.append(f)
    for f in candidates:
        if f.name.strip().lower() == "moodys.xlsx":
            return f
    return candidates[0] if candidates else None


def value(series, month):
    return float(series[month])


# ==================================================
# PARAMETERS / COEFFICIENTS
# ==================================================

class Parameters:
    """Parameter / Value block of one sheet."""

    def __init__(self, file, sheet):
        t = read_table(file, sheet, "Parameter")
        self.values = {norm(k): v for k, v in zip(t["Parameter"], t["Value"])}

    def get(self, name):
        v = self.values[norm(name)]
        return v.strip() if isinstance(v, str) else v

    def num(self, name):
        return float(self.get(name))

    def int(self, name):
        return int(float(self.get(name)))

    def text(self, name):
        return str(self.get(name)).strip()

    def yes(self, name):
        return norm(self.get(name)) in {"yes", "y", "true", "1"}

    def month(self, name):
        return to_month(self.get(name))


class Coefficients:
    """Model / Term / Coefficient table of one sheet."""

    def __init__(self, file, sheet):
        t = read_table(file, sheet, "Model")
        self.values = {
            (norm(m), norm(term)): float(v)
            for m, term, v in zip(t["Model"], t["Term"], t["Coefficient"])
        }

    def __call__(self, model, term):
        return self.values[(norm(model), norm(term))]


# ==================================================
# INPUTS
# ==================================================

def read_history(p, data_sheet):
    """Monthly revenue history (sum of the Revenue Columns) up to ORIGIN."""
    df = read_sheet(DATA_FILE, data_sheet)
    date_col = find_column(df, p.text("Date Column"))
    cols = [find_column(df, c.strip()) for c in p.text("Revenue Columns").split(",") if c.strip()]

    df = df.dropna(subset=cols, how="all")
    revenue = df[cols].apply(pd.to_numeric, errors="coerce").sum(axis=1, min_count=len(cols))
    s = pd.Series(revenue.values, index=pd.PeriodIndex(df[date_col].apply(to_month), freq="M"))
    s = s.sort_index()
    return s[s.index <= ORIGIN]


def read_moody_column(moody_file, sheet, date_name, column, frequency):
    """Monthly Series for one Moody column."""
    df = read_sheet(moody_file, sheet)
    convert = to_month if frequency == "monthly" else to_quarter
    periods = df[find_column(df, date_name)].apply(convert)
    s = pd.Series(
        pd.to_numeric(df[find_column(df, column)], errors="coerce").values,
        index=periods.values,
    )
    s = s[s.index.notna()].dropna()

    if frequency == "quarterly":
        # carry each quarterly level through the three months of that quarter
        s = pd.Series(
            {m: v for q, v in s.items() for m in pd.period_range(
                q.asfreq("M", "start"), periods=3, freq="M")}
        )
    s.index = pd.PeriodIndex(s.index, freq="M")
    return s.sort_index()


def load_macro_paths(sheet, moody_date_column):
    """{scenario: {variable: monthly Series}} for the macro variables of one sheet."""
    moody_file = find_moody_file()
    t = read_table(MODEL_FILE, sheet, "Variable")

    paths = {s: {} for s in SCENARIOS}
    for _, r in t.iterrows():
        var = str(r["Variable"]).strip()
        freq = norm(r["Frequency"]) if pd.notna(r["Frequency"]) else "monthly"
        moody_sheet = MOODY_MONTHLY_SHEET if freq == "monthly" else MOODY_QUARTERLY_SHEET
        raw = {
            s: read_moody_column(
                moody_file, moody_sheet, moody_date_column, str(r[f"{s} Column"]).strip(), freq
            )
            for s in SCENARIOS
        }

        history = raw["Baseline"][raw["Baseline"].index <= ORIGIN]
        for s in SCENARIOS:
            paths[s][var] = pd.concat([history, raw[s].reindex(HORIZON)])
    return paths


def read_interpolations():
    t = read_table(MODEL_FILE, MERCHANT_SHEET, "Interpolation Start")
    return [
        (to_month(a), to_month(b))
        for a, b in zip(t["Interpolation Start"], t["Interpolation End"])
    ]


# ==================================================
# MODELS
# ==================================================

def commercial_overlay(p, month):
    start = p.month("Overlay Start")
    end = p.month("Overlay End")
    if month < start:
        return 0.0
    if month > end:
        return p.num("Overlay Held Value")
    position = month.ordinal - start.ordinal + 1
    return p.num("Overlay Intercept") + p.num("Overlay Slope") * position


def forecast_commercial(history, macro, p, c, use_overlay):
    levels = history.to_dict()
    held = p.num("Overlay Held Value") if use_overlay else 0.0

    def overlay(month):
        return commercial_overlay(p, month) if use_overlay else 0.0

    def long_run(month):
        return c("Commercial Long", "Intercept") + c("Commercial Long", "CPI") * value(
            macro["CPI"], month
        )

    ec = {}
    for month in pd.period_range(HORIZON[0] - 12, periods=12, freq="M"):
        fitted = long_run(month)
        ec[month] = 100 * (value(levels, month) - fitted) / fitted - overlay(month)

    growth = {m: 100 * (v / levels[m - 12] - 1) for m, v in levels.items() if m - 12 in levels}

    for month in HORIZON:
        profits = macro["Corporate Profits"]
        profits_growth = 100 * (value(profits, month - 2) / value(profits, month - 14) - 1)
        g = (
            c("Commercial Short", "Intercept")
            + c("Commercial Short", "EC Lag 12") * value(ec, month - 12)
            + c("Commercial Short", "Growth Lag 1") * value(growth, month - 1)
            + c("Commercial Short", "Growth Lag 6") * value(growth, month - 6)
            + c("Commercial Short", "Profits Growth Lag 2") * profits_growth
        )
        rev = value(levels, month - 12) * (1 + g / 100)
        fitted = long_run(month)
        levels[month], growth[month] = rev, g
        ec[month] = 100 * (rev - fitted) / fitted - held

    return pd.Series({m: levels[m] for m in HORIZON})


def forecast_consumer(history, macro, c):
    levels = history.to_dict()
    log_change = {
        m: 100 * (math.log(v) - math.log(levels[m - 1]))
        for m, v in levels.items()
        if m - 1 in levels
    }
    retail = macro["Retail Sales"]

    for month in HORIZON:
        retail_ma3 = float(np.mean([
            100 * (value(retail, month - k) / value(retail, month - k - 1) - 1)
            for k in range(3)
        ]))
        g = (
            c("Consumer", "Intercept")
            + c("Consumer", "Log Change Lag 1") * value(log_change, month - 1)
            + c("Consumer", "Log Change Lag 2") * value(log_change, month - 2)
            + c("Consumer", "January") * float(month.month == 1)
            + c("Consumer", "December") * float(month.month == 12)
            + c("Consumer", "Retail Sales Change MA3") * retail_ma3
        )
        rev = value(levels, month - 1) * math.exp(g / 100)
        levels[month], log_change[month] = rev, g

    return pd.Series({m: levels[m] for m in HORIZON})


def adjust_merchant(history, windows, already_adjusted):
    adjusted = history.copy()
    if already_adjusted:
        return adjusted
    for left, right in windows:
        interior = pd.period_range(left + 1, right - 1, freq="M")
        if not any(m in history.index for m in interior):
            continue
        distance = right.ordinal - left.ordinal
        for m in interior:
            adjusted.loc[m] = history[left] + (m.ordinal - left.ordinal) / distance * (
                history[right] - history[left]
            )
    return adjusted


def forecast_merchant(history, macro, c, windows, already_adjusted):
    levels = adjust_merchant(history, windows, already_adjusted).to_dict()
    food = macro["Food Services Sales"]

    def long_run(month):
        return (
            c("Merchant Long", "Intercept")
            + c("Merchant Long", "Food Services Sales") * value(food, month)
            + c("Merchant Long", "Employment") * value(macro["Employment"], month)
        )

    for month in HORIZON:
        prior = value(levels, month - 1)
        change = (
            c("Merchant Short", "Intercept")
            + c("Merchant Short", "EC Lag 1") * (prior - long_run(month - 1))
            + c("Merchant Short", "Change Lag 1") * (prior - value(levels, month - 2))
            + c("Merchant Short", "Food Services Sales Change Lag 1")
            * (value(food, month - 1) - value(food, month - 2))
        )
        levels[month] = prior + change

    return pd.Series({m: levels[m] for m in HORIZON})


def forecast_debit(p):
    """Flat quarterly debit fee for each scenario."""
    return {s: pd.Series(p.num(s), index=QUARTERS) for s in SCENARIOS}


def to_quarterly(monthly):
    quarter = [m.asfreq("Q-DEC") for m in monthly.index]
    return monthly.groupby(quarter).sum().reindex(QUARTERS)


# ==================================================
# WRITE OUTPUT (only the Card sheet)
# ==================================================

def write_output(components, total_label, decimals):
    """components: list of (label, {"Baseline": Series, "Stress": Series}, in_total)."""
    OUTPUT_FILE.parent.mkdir(parents=True, exist_ok=True)

    if OUTPUT_FILE.exists():
        wb = load_workbook(OUTPUT_FILE)
        if OUTPUT_SHEET in wb.sheetnames:
            position = wb.sheetnames.index(OUTPUT_SHEET)
            del wb[OUTPUT_SHEET]
        else:
            position = len(wb.sheetnames)
        ws = wb.create_sheet(OUTPUT_SHEET, position)
    else:
        wb = Workbook()
        ws = wb.active
        ws.title = OUTPUT_SHEET

    fmt = number_format(decimals)
    first_q_col = 3
    last_q_col = first_q_col + len(QUARTERS) - 1
    total_col = last_q_col + 1
    first_letter = get_column_letter(first_q_col)
    last_letter = get_column_letter(last_q_col)

    ws.cell(row=1, column=2, value="Quarter")
    for i, q in enumerate(QUARTERS):
        ws.cell(row=1, column=first_q_col + i, value=str(q))
    ws.cell(row=1, column=total_col, value="Total")

    row = 2
    rows_by_scenario = {s: [] for s in SCENARIOS}

    for label, series, in_total in components:
        for scenario in SCENARIOS:
            if scenario == "Baseline":
                ws.cell(row=row, column=1, value=label)
            ws.cell(row=row, column=2, value=scenario)
            if in_total:
                rows_by_scenario[scenario].append(row)

            for i, q in enumerate(QUARTERS):
                v = round(float(series[scenario][q]), decimals)
                ws.cell(
                    row=row, column=first_q_col + i, value=int(v) if decimals <= 0 else v
                ).number_format = fmt

            ws.cell(
                row=row,
                column=total_col,
                value=f"=SUM({first_letter}{row}:{last_letter}{row})",
            ).number_format = fmt
            row += 1

    for scenario in SCENARIOS:
        if scenario == "Baseline":
            ws.cell(row=row, column=1, value=total_label)
        ws.cell(row=row, column=2, value=scenario)
        for col in range(first_q_col, total_col + 1):
            letter = get_column_letter(col)
            refs = ",".join(f"{letter}{r}" for r in rows_by_scenario[scenario])
            ws.cell(row=row, column=col, value=f"=SUM({refs})").number_format = fmt
        row += 1

    wb.save(OUTPUT_FILE)
    wb.close()


# ==================================================
# MAIN
# ==================================================

def main():
    general = Parameters(MODEL_FILE, GENERAL_SHEET)
    decimals = general.int("Decimal Places")
    moody_date = general.text("Moody Date Column")

    p = {
        "commercial": Parameters(MODEL_FILE, COMMERCIAL_SHEET),
        "consumer": Parameters(MODEL_FILE, CONSUMER_SHEET),
        "merchant": Parameters(MODEL_FILE, MERCHANT_SHEET),
    }
    c = {
        "commercial": Coefficients(MODEL_FILE, COMMERCIAL_SHEET),
        "consumer": Coefficients(MODEL_FILE, CONSUMER_SHEET),
        "merchant": Coefficients(MODEL_FILE, MERCHANT_SHEET),
    }
    macro = {
        "commercial": load_macro_paths(COMMERCIAL_SHEET, moody_date),
        "consumer": load_macro_paths(CONSUMER_SHEET, moody_date),
        "merchant": load_macro_paths(MERCHANT_SHEET, moody_date),
    }
    history = {
        "commercial": read_history(p["commercial"], COMMERCIAL_DATA_SHEET),
        "consumer": read_history(p["consumer"], CONSUMER_DATA_SHEET),
        "merchant": read_history(p["merchant"], MERCHANT_DATA_SHEET),
    }

    windows = read_interpolations()
    already_adjusted = p["merchant"].yes("History Already Adjusted")

    names = ("commercial_before", "commercial_after", "consumer", "merchant")
    to_usd = {
        "commercial_before": p["commercial"].num("To USD"),
        "commercial_after": p["commercial"].num("To USD"),
        "consumer": p["consumer"].num("To USD"),
        "merchant": p["merchant"].num("To USD"),
    }

    results = {name: {} for name in names}
    for s in SCENARIOS:
        monthly = {
            "commercial_before": forecast_commercial(
                history["commercial"], macro["commercial"][s], p["commercial"], c["commercial"],
                use_overlay=False,
            ),
            "commercial_after": forecast_commercial(
                history["commercial"], macro["commercial"][s], p["commercial"], c["commercial"],
                use_overlay=True,
            ),
            "consumer": forecast_consumer(history["consumer"], macro["consumer"][s], c["consumer"]),
            "merchant": forecast_merchant(
                history["merchant"], macro["merchant"][s], c["merchant"], windows, already_adjusted
            ),
        }
        for name, series in monthly.items():
            results[name][s] = to_quarterly(series * to_usd[name])

    debit = Parameters(MODEL_FILE, DEBIT_SHEET)
    components = [
        (p["commercial"].text("Before Overlay Label"), results["commercial_before"], False),
        (p["commercial"].text("After Overlay Label"), results["commercial_after"], True),
        (p["consumer"].text("Label"), results["consumer"], True),
        (p["merchant"].text("Label"), results["merchant"], True),
        (debit.text("Label"), forecast_debit(debit), True),
    ]

    write_output(components, general.text("Total Label"), decimals)


if __name__ == "__main__":
    main()
