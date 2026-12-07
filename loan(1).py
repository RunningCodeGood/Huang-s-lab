"""
Loan fee forecast -> result/forecast.xlsx, sheet "Loan"
(other sheets are not touched, no formatting is applied)

All column names, coefficients and parameters are read from source/loan.xlsx:
    Parameters       Section / Parameter / Value
    Coefficients     Model / Term / Value
    Macro Variables  Variable / Baseline Column / Stress Column
Quarterly macro levels are read from the Quarterly sheet of source/Moodys.xlsx.
All columns, including the date column, are found by header name, so their
order and position do not matter.

Model (quarterly, for scenario s in {Baseline, Stress}, using that scenario's columns):
    Growth(X, q)  = X(q) / X(q-1) - 1
    Change(X, q)  = X(q) - X(q-1)

  Mortgage Fees
    Rate(q)       = Intercept
                    + Originations Growth * Growth(Mortgage Originations, q)
                    + Treasury Change     * Change(Treasury 10Y, q)
    Fee(q)        = Starting Fee * product over forecast quarters up to q of (1 + Rate)

  Non Mortgage Loan Fees
    Rate(q)       = Intercept
                    + CPPI Growth Lag 1   * Growth(CPPI, q-1)
                    + SP500 Growth Lag 1  * Growth(SP500, q-1)
                    + Unemployment Change * Change(Unemployment, q)
    Fee(q)        = Balance * Rate(q)

  Loan Fees Total = sum of the two components (Excel SUM formulas)
"""

from pathlib import Path

import pandas as pd
from openpyxl import Workbook, load_workbook
from openpyxl.utils import get_column_letter

# ==================================================
# FILES / SHEETS / QUARTERS (fixed)
# ==================================================

BASE_DIR = Path(__file__).resolve().parent
SOURCE_FILE = BASE_DIR / "source" / "loan.xlsx"
OUTPUT_FILE = BASE_DIR / "result" / "forecast.xlsx"
MOODY_FILE_PREFIX = "moody"

PARAMETERS_SHEET = "Parameters"
COEFFICIENTS_SHEET = "Coefficients"
MACRO_SHEET = "Macro Variables"
MOODY_SHEET = "Quarterly"
OUTPUT_SHEET = "Loan"

QUARTERS = pd.period_range("2026Q1", "2028Q1", freq="Q-DEC")
SCENARIOS = ("Baseline", "Stress")
MACRO_VARIABLES = (
    "Mortgage Originations",
    "Treasury 10Y",
    "SP500",
    "Unemployment",
    "CPPI",
)


# ==================================================
# HELPERS
# ==================================================

def norm(text):
    return " ".join(str(text).split()).casefold()


def find_column(df, expected_name):
    lookup = {norm(c): c for c in df.columns}
    key = norm(expected_name)
    if key not in lookup:
        raise KeyError(
            f"Column '{expected_name}' not found. Available: {list(df.columns)}"
        )
    return lookup[key]


def read_sheet(file, sheet_name):
    df = pd.read_excel(file, sheet_name=sheet_name, engine="openpyxl")
    df.columns = [str(c).strip() for c in df.columns]
    return df


def to_quarter(value):
    """'2026Q1' / quarter-end YYYYMM / a date -> quarterly Period."""
    if pd.isna(value):
        return None
    if isinstance(value, pd.Timestamp):
        return value.to_period("Q-DEC")
    text = str(value).strip().upper().replace(" ", "")
    if text.endswith(".0"):
        text = text[:-2]
    if len(text) == 6 and text[:4].isdigit() and text[4] == "Q" and text[5] in "1234":
        return pd.Period(text, freq="Q-DEC")
    if text.isdigit() and len(text) == 6 and 1 <= int(text[4:]) <= 12:
        return pd.Period(year=int(text[:4]), month=int(text[4:]), freq="M").asfreq("Q-DEC")
    parsed = pd.to_datetime(value, errors="coerce")
    return None if pd.isna(parsed) else parsed.to_period("Q-DEC")


def find_moody_file():
    """Moodys.xlsx in source/ or next to this script; else any Moody*.xlsx."""
    candidates = []
    for folder in (BASE_DIR / "source", BASE_DIR):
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
    if candidates:
        return candidates[0]
    raise FileNotFoundError(
        f"No Moody*.xlsx found in {BASE_DIR / 'source'} or {BASE_DIR}"
    )


def value_at(series, quarter, label):
    v = series.get(quarter)
    return float("nan") if v is None or pd.isna(v) else float(v)


# ==================================================
# PARAMETERS / COEFFICIENTS / MACRO DEFINITIONS
# ==================================================

class Parameters:
    def __init__(self, file):
        df = read_sheet(file, PARAMETERS_SHEET)
        section_col = find_column(df, "Section")
        param_col = find_column(df, "Parameter")
        value_col = find_column(df, "Value")

        df = df.dropna(subset=[section_col, param_col])
        self.values = {
            (norm(r[section_col]), norm(r[param_col])): r[value_col]
            for _, r in df.iterrows()
        }

    def get(self, section, parameter):
        key = (norm(section), norm(parameter))
        if key not in self.values or pd.isna(self.values[key]):
            raise KeyError(
                f"Parameter missing in '{PARAMETERS_SHEET}' sheet: "
                f"Section='{section}', Parameter='{parameter}'"
            )
        v = self.values[key]
        return v.strip() if isinstance(v, str) else v

    def num(self, section, parameter):
        return float(self.get(section, parameter))

    def int(self, section, parameter):
        return int(float(self.get(section, parameter)))

    def text(self, section, parameter):
        return str(self.get(section, parameter)).strip()


class Coefficients:
    def __init__(self, file):
        df = read_sheet(file, COEFFICIENTS_SHEET)
        model_col = find_column(df, "Model")
        term_col = find_column(df, "Term")
        value_col = find_column(df, "Value")
        df = df.dropna(subset=[model_col, term_col])
        self.values = {
            (norm(r[model_col]), norm(r[term_col])): r[value_col]
            for _, r in df.iterrows()
        }

    def __call__(self, model, term):
        v = pd.to_numeric(self.values.get((norm(model), norm(term))), errors="coerce")
        if pd.isna(v):
            raise KeyError(
                f"'{COEFFICIENTS_SHEET}': Model='{model}', Term='{term}' "
                "is missing or not a number"
            )
        return float(v)


def read_macro_definitions(file):
    """{variable: {"Baseline": column name, "Stress": column name}}."""
    df = read_sheet(file, MACRO_SHEET)
    var_col = find_column(df, "Variable")
    b_col = find_column(df, "Baseline Column")
    s_col = find_column(df, "Stress Column")
    rows = {norm(v): (b, s) for v, b, s in zip(df[var_col], df[b_col], df[s_col]) if pd.notna(v)}

    result = {}
    for var in MACRO_VARIABLES:
        if norm(var) not in rows:
            raise KeyError(f"'{MACRO_SHEET}' has no row for '{var}'")
        b, s = rows[norm(var)]
        result[var] = {"Baseline": str(b).strip(), "Stress": str(s).strip()}
    return result


# ==================================================
# MACRO DATA
# ==================================================

def read_macro(p, definitions):
    """{scenario: {variable: quarterly Series}} from the Moody file."""
    df = read_sheet(find_moody_file(), MOODY_SHEET)

    date_col = find_column(df, p.text("Moody", "Date Column"))
    quarters = df[date_col].apply(to_quarter)

    paths = {s: {} for s in SCENARIOS}
    for var, d in definitions.items():
        for s in SCENARIOS:
            col = find_column(df, d[s])
            series = pd.Series(pd.to_numeric(df[col], errors="coerce").values, index=quarters.values)
            series = series[series.index.notna()].dropna()
            series = series[~series.index.duplicated(keep="last")]
            paths[s][var] = series.sort_index()

    return paths


# ==================================================
# MODELS
# ==================================================

def growth(series, q, label):
    return value_at(series, q, label) / value_at(series, q - 1, label) - 1


def change(series, q, label):
    return value_at(series, q, label) - value_at(series, q - 1, label)


def mortgage_fees(macro, p, c):
    fee = p.num("Mortgage", "Starting Fee")
    values = []
    for q in QUARTERS:
        rate = (
            c("Mortgage", "Intercept")
            + c("Mortgage", "Originations Growth")
            * growth(macro["Mortgage Originations"], q, "Mortgage Originations")
            + c("Mortgage", "Treasury Change")
            * change(macro["Treasury 10Y"], q, "Treasury 10Y")
        )
        fee *= 1 + rate
        values.append(fee)
    return pd.Series(values, index=QUARTERS)


def non_mortgage_fees(macro, p, c):
    balance = p.num("Non Mortgage", "Balance")
    values = []
    for q in QUARTERS:
        rate = (
            c("Non Mortgage", "Intercept")
            + c("Non Mortgage", "CPPI Growth Lag 1") * growth(macro["CPPI"], q - 1, "CPPI")
            + c("Non Mortgage", "SP500 Growth Lag 1") * growth(macro["SP500"], q - 1, "SP500")
            + c("Non Mortgage", "Unemployment Change")
            * change(macro["Unemployment"], q, "Unemployment")
        )
        values.append(balance * rate)
    return pd.Series(values, index=QUARTERS)


# ==================================================
# WRITE OUTPUT (only the Loan sheet, no formatting)
# ==================================================

def write_output(components, total_label, decimals):
    """components: list of (label, {"Baseline": Series, "Stress": Series})."""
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

    # thousands separators: 123,123,123 (or 123,123.45 with decimals)
    number_format = "#,##0" + ("." + "0" * decimals if decimals > 0 else "")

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

    for label, series in components:
        for scenario in SCENARIOS:
            if scenario == "Baseline":
                ws.cell(row=row, column=1, value=label)
            ws.cell(row=row, column=2, value=scenario)
            rows_by_scenario[scenario].append(row)

            for i, q in enumerate(QUARTERS):
                v = series[scenario][q]
                if pd.notna(v):
                    v = round(float(v), decimals)
                    cell = ws.cell(row=row, column=first_q_col + i, value=int(v) if decimals <= 0 else v)
                    cell.number_format = number_format

            cell = ws.cell(
                row=row,
                column=total_col,
                value=f"=SUM({first_letter}{row}:{last_letter}{row})",
            )
            cell.number_format = number_format
            row += 1

    for scenario in SCENARIOS:
        if scenario == "Baseline":
            ws.cell(row=row, column=1, value=total_label)
        ws.cell(row=row, column=2, value=scenario)
        for col in range(first_q_col, total_col + 1):
            letter = get_column_letter(col)
            refs = ",".join(f"{letter}{r}" for r in rows_by_scenario[scenario])
            cell = ws.cell(row=row, column=col, value=f"=SUM({refs})")
            cell.number_format = number_format
        row += 1

    wb.save(OUTPUT_FILE)
    wb.close()


# ==================================================
# MAIN
# ==================================================

def main():
    if not SOURCE_FILE.exists():
        raise FileNotFoundError(f"Source file not found: {SOURCE_FILE}")

    p = Parameters(SOURCE_FILE)
    c = Coefficients(SOURCE_FILE)
    decimals = p.int("General", "Decimal Places")

    macro = read_macro(p, read_macro_definitions(SOURCE_FILE))

    mortgage = {s: mortgage_fees(macro[s], p, c) for s in SCENARIOS}
    non_mortgage = {s: non_mortgage_fees(macro[s], p, c) for s in SCENARIOS}

    components = [
        (p.text("General", "Mortgage Label"), mortgage),
        (p.text("General", "Non Mortgage Label"), non_mortgage),
    ]
    total_label = p.text("General", "Total Label")
    write_output(components, total_label, decimals)


if __name__ == "__main__":
    main()
