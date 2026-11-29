"""
Supplementary Data Tables 3-11 as an editable Word document (Times New Roman,
horizontal rules only), built from the CSV outputs of 01-04. Table notes that
report numbers are filled from the same outputs.
Run from the repository root: python3 analysis/06_tables_docx.py
"""
import copy
import csv
import math
import re

from docx import Document
from docx.enum.section import WD_ORIENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Pt
from docx.text.run import Run

OUT = "analysis/outputs/"
DOCX = "analysis/tables/manuscript_tables.docx"
MINUS = "−"


def rd(name):
    with open(OUT + name, newline="") as f:
        return list(csv.DictReader(f))


def num(x):
    try:
        v = float(x)
    except (TypeError, ValueError):
        return None
    return None if math.isnan(v) else v


def f(x, d=2):
    v = num(x)
    return "–" if v is None else f"{v:+.{d}f}"


def fp(x):
    v = num(x)
    if v is None:
        return "–"
    return "< 0.001" if v < 0.001 else f"{v:.3f}"


def ci(lo, hi, d=2):
    return "–" if num(lo) is None else f"{float(lo):.{d}f} to {float(hi):.{d}f}"


# 1. DOCUMENT AND TABLE STYLE
# ===========================================================================
doc = Document()
st = doc.styles["Normal"]
st.font.name = "Times New Roman"
st.font.size = Pt(10)
st.element.rPr.rFonts.set(qn("w:eastAsia"), "Times New Roman")
sec = doc.sections[0]
sec.orientation = WD_ORIENT.LANDSCAPE
sec.page_width, sec.page_height = sec.page_height, sec.page_width


def border(cell, top=None, bottom=None):
    tc = cell._tc.get_or_add_tcPr()
    b = OxmlElement("w:tcBorders")
    for side, w in (("top", top), ("bottom", bottom)):
        if w:
            e = OxmlElement(f"w:{side}")
            e.set(qn("w:val"), "single"); e.set(qn("w:sz"), str(w)); e.set(qn("w:color"), "000000")
            b.append(e)
    tc.append(b)


def table(title, header, rows, note=None):
    doc.add_paragraph().add_run(title).bold = True
    t = doc.add_table(rows=1, cols=len(header))
    for i, h in enumerate(header):
        c = t.rows[0].cells[i]; c.text = h; c.paragraphs[0].runs[0].bold = True; border(c, top=12, bottom=8)
    for r in rows:
        cells = t.add_row().cells
        for i, v in enumerate(r):
            cells[i].text = str(v)
    for c in t.rows[-1].cells:
        border(c, bottom=12)
    for row in t.rows:
        for c in row.cells:
            for p in c.paragraphs:
                for run in p.runs:
                    run.font.size = Pt(9)
    if note:
        r = doc.add_paragraph().add_run(note); r.italic = True; r.font.size = Pt(8.5)
    doc.add_paragraph()


U = {"pm25": "PM2.5 (µg/m3)", "pm10": "PM10 (µg/m3)", "temp": "Temperature (°C)"}
R = rd("results_comprehensive.csv")

# 2. SUPPLEMENTARY DATA TABLE 3: CALIBRATION PERFORMANCE
# ===========================================================================
M = {"Uncalibrated": "Uncalibrated", "Random Forest": "Random Forest (primary, PM2.5)", "Linear": "Linear (sensitivity)",
     "Random Forest, temperature and humidity only": "Random Forest, temperature and humidity only"}
pol = lambda x: x.upper().replace("PM25", "PM2.5")
rows = [[pol(r["pollutant"]), M[r["method"]], r["validation"].replace("A: ", "").replace("B: ", ""), r["n"], f"{float(r['RMSE']):.2f}", f"{float(r['bias']):+.2f}", f"{float(r['r']):.2f}"]
        for r in rd("calibration_validation.csv") if not (r["pollutant"] == "pm10" and r["method"] == "Uncalibrated" and r["validation"].startswith("B"))]
rows += [[pol(r["pollutant"]), M[r["method"]], "new units; training excludes test windows", r["n"], f"{float(r['RMSE']):.2f}", f"{float(r['bias']):+.2f}", f"{float(r['r']):.2f}"]
         for r in rd("calibration_time_holdout.csv") if "outside" in r["training"]]
st2 = rd("calibration_stage2_units.csv")
rf_valid = [r for r in st2 if r["calibration"] == "Random Forest" and r["batch"] != "B2_DecJan2026"]
rf_note = ("Stage 2 under the Random Forest increased held-out error for every unit co-located with valid reference data and was not applied. "
           if all(float(r["RMSE_stage2_heldout"]) >= float(r["RMSE_stage1"]) for r in rf_valid) else "")
s3 = [r for r in st2 if r["calibration"] == "Linear" and r["unit"] == "Site 3"][0]
lin_note = (f"Linear sensitivity analysis, Stage 2 (Site 3 unit, applied after co-location): Vaisala = {float(s3['intercept']):.3f} + {float(s3['slope']):.3f} × Stage 1 "
            f"({s3['n']} paired hours; held-out RMSE {float(s3['RMSE_stage1']):.2f} to {float(s3['RMSE_stage2_heldout']):.2f} µg/m3).").replace("= -", f"= {MINUS}")
table("Supplementary Data Table 3 | Calibration performance (µg/m3).", ["Pollutant", "Method", "Validation", "Paired hours", "RMSE", "Bias", "r"], rows,
      "New units: field units not used in training, co-located at SERC (Batches 1 and 3). Week-blocked: cross-validation by week at SERC. "
      "Uncalibrated PM10 at SERC is omitted (invalid sensor codes). " + rf_note + lin_note)

# 3. SUPPLEMENTARY DATA TABLE 4: AQI CATEGORIES
# ===========================================================================
A = rd("aqi_reclassification_pm25.csv"); B = rd("aqi_categories_pm10.csv")
n25 = sum(int(r["site_days"]) for r in A)
bl = {"Good": "Good", "Moderate": "Moderate", "USG": "Unhealthy for Sensitive Groups"}
pm10_txt = ", ".join((f"one site-day {bl.get(r['sensor_reported'], r['sensor_reported'])}" if int(r["site_days"]) == 1 else f"{100 * float(r['share']):.1f}% {bl.get(r['sensor_reported'], r['sensor_reported'])}") for r in B)
table("Supplementary Data Table 4 | EPA AQI category of PM2.5 site-days from raw sensor readings and after calibration.", ["Raw category", "Calibrated category", "Site-days", "Share"],
      [[r["raw"], r["calibrated"], r["site_days"], f"{100 * float(r['share']):.1f}%"] for r in A],
      f"{n25:,} site-days; 2024 PM2.5 AQI breakpoints. PM10 (uncalibrated): {pm10_txt}.")

# 4. SUPPLEMENTARY DATA TABLE 5: SVI ASSOCIATIONS
# ===========================================================================
S = [r for r in R if r["predictor"].startswith("SVI (per 10 points)") or "SVI (per 10 percentile" in r["predictor"]]
rows = []
for per_type in ("Overall", "season", "month"):
    for r in S:
        if (per_type == "Overall" and r["period"].startswith("Overall")) or (per_type == "season" and r["tier"] == "Secondary") or (per_type == "month" and r["tier"] == "Exploratory"):
            rows.append([U[r["outcome"]], r["period"].replace(" (1 Dec 2024 - 31 Mar 2026)", ""), f(r["estimate"], 3), ci(r["lo"], r["hi"], 3), r["stat"], r["df"], fp(r["p"]), fp(r["p_adj"]), r["sites"], r["obs"]])
est_months = {r["period"] for r in R if r["predictor"] == "SVI (per 10 points), adjusted" and r["tier"] == "Exploratory"}
all_months = [f"{y}-{m:02d}" for y in (2024, 2025, 2026) for m in range(1, 13) if "2024-12" <= f"{y}-{m:02d}" <= "2026-03"]
missing = [__import__("datetime").date(int(m[:4]), int(m[5:]), 1).strftime("%B %Y") for m in all_months if m not in est_months]
table("Supplementary Data Table 5 | Associations between social vulnerability and PM concentrations: overall, seasonal and monthly.",
      ["Outcome", "Period", "Estimate per 10 SVI points", "95% CI", "Test", "df", "p", "Holm p", "Sites", "Site-days"], rows,
      "Primary specification: population density and zoning (Residential, Commercial, Industrial, Mixed use) as covariates. Period-specific df = sites observed in the period minus 6; periods with df < 2 are reported without inference. "
      f"Holm adjustment within each pollutant across seasons or across inferential months. Not estimable: {' and '.join(missing)} (fewer than five sites).")

# 5. SUPPLEMENTARY DATA TABLES 6 AND 7: HOLC FULL PERIOD
# ===========================================================================
H = [r for r in R if r["tier"] == "Primary" and r["predictor"].startswith("HOLC")]
table("Supplementary Data Table 6 | Differences among HOLC grades in PM2.5, PM10 and air temperature, adjusted for population density.",
      ["Outcome", "Test or contrast", "Difference", "95% CI", "Test", "df", "p", "Holm p (6 pairs)", "Sites", "Site-days"],
      [[U[r["outcome"]], r["predictor"].replace("HOLC: ", ""), f(r["estimate"]), ci(r["lo"], r["hi"]), r["stat"], r["df"], fp(r["p"]), fp(r["p_adj"]), r["sites"], r["obs"]] for r in H],
      "Site-level analysis of time-matched site differences (date effects removed), with population density as covariate. Holm adjustment across all six grade pairs; no contrast was prespecified.")
table("Supplementary Data Table 7 | Adjusted grade means relative to the same-hour network mean, at mean population density.", ["Outcome", "HOLC grade", "Adjusted mean difference from network"],
      [[U[r["outcome"]], r["grade"], f(r["adj_mean"])] for r in rd("model_holc_adjusted_means.csv")],
      "Values are differences from the mean of all active sites in the same hour; pairwise differences between grades equal the contrasts in Supplementary Data Table 6.")

# 6. SUPPLEMENTARY DATA TABLE 8: SEASONAL HOLC DIFFERENCES
# ===========================================================================
HP = [r for r in R if r["tier"] == "Secondary" and r["predictor"] in ("HOLC: D vs Not Graded", "HOLC: D vs C", "HOLC: C vs Not Graded", "HOLC: IC vs Not Graded", "HOLC omnibus within period")]
inter = {r["outcome"]: r for r in rd("model_period_tests.csv") if r["analysis"] == "HOLC grade x period" and r["period_type"] == "season"}
int_txt = "; ".join(f"{lab} F({int(float(inter[y]['df1']))}, {int(float(inter[y]['df2']))}) = {float(inter[y]['F']):.2f}, p = {float(inter[y]['p']):.2g}"
                    for y, lab in (("temp", "temperature"), ("pm25", "PM2.5"), ("pm10", "PM10")))
table("Supplementary Data Table 8 | Seasonal HOLC grade differences (secondary analyses).",
      ["Outcome", "Season", "Test or contrast", "Difference", "95% CI", "Test", "df", "p", "Holm p (5 seasons)", "Sites", "Site-days"],
      [[U[r["outcome"]], r["period"], r["predictor"].replace("HOLC: ", ""), f(r["estimate"]) if r["estimate"] else "–", ci(r["lo"], r["hi"]), r["stat"], r["df"], fp(r["p"]), fp(r["p_adj"]), r["sites"], r["obs"]] for r in HP],
      f"Grade x season interaction: {int_txt}. Monthly HOLC results are exploratory and reported in the CSV results file.")

# 7. SUPPLEMENTARY DATA TABLE 9: SEQUENTIAL COMPARISON
# ===========================================================================
lab = {"H0": "Submitted ANCOVA (site-days as independent observations)", "H0b": "Density-adjusted contrasts", "H1": "Site-clustered (CR2) standard errors", "H2": "Mixed model, site random intercept",
       "H3": "Date fixed effects (site-level two-stage)", "H3b": "ANCOVA with date fixed effects and CR2 errors", "H4": "FEMA NRI population density", "H4c": "Concentrations instead of AQI",
       "H5": "Linear calibration, hourly rebuild", "H6": "Time-matched hourly comparison", "H6s": "Time-matched, ANCOVA with CR2 errors", "H7": "Site-week clustered first-stage covariance"}
SEQ = rd("model_holc_sequential.csv")
rows = [[lab.get(r["step"], r["step"]), U[r["outcome"]], r["units"], f(r["D_vs_NG"]), ci(r["lo"], r["hi"]), fp(r["p"]), f"F({float(r['df1']):.0f}, {float(r['df2']):.1f}) = {float(r['F']):.2f}", fp(r["omnibus_p"])]
        for r in SEQ if r["outcome"] == "temp" or r["step"] in ("H0", "H1", "H3", "H4c", "H5", "H6")]
rows += [["Read-failure codes removed: " + r["analysis"], "Temperature (°C)", "deg C", f(r["estimate"]), ci(r["lo"], r["hi"]), fp(r["p"]), f"F = {float(r['omnibus_F']):.2f}", fp(r["omnibus_p"])]
         for r in rd("model_holc_read_failure_check.csv") if r["contrast"] == "D vs Not Graded"]
top = max(rd("qc_read_failure_hours.csv"), key=lambda r: int(r["tr_zero_hours"]))["site"]
grade_of = {r["site"]: r["housing_grade"] for r in rd("figdata_site_days.csv")}
table("Supplementary Data Table 9 | Sequential comparison from a site-day ANCOVA to the site-level analysis (each step adds one change).",
      ["Step", "Outcome", "Units", "D vs Not Graded", "95% CI", "p", "Omnibus", "Omnibus p"], rows,
      "Site-level PM rows in Supplementary Data Table 6 additionally apply the channel-failure QC. Read-failure rows isolate the effect of simultaneous T = RH = 0 codes, "
      f"concentrated at {top} ({grade_of[top]}).")

# 8. SUPPLEMENTARY DATA TABLES 10 AND 11: SENSITIVITY, RANK AND LEVERAGE
# ===========================================================================
SO = rd("sensitivity_overall.csv")
summer = [r for r in rd("sensitivity_seasonal.csv") if r["outcome"] == "temp" and r["period"] == "Summer 2025" and r["term"] == "D vs Not Graded" and r["variant"].startswith("Leave out")]
lo_est = [float(r["estimate"]) for r in summer]; n_sig = sum(float(r["p"]) < 0.05 for r in summer)
sig_txt = f"remained nominally significant in all {len(summer)}" if n_sig == len(summer) else f"remained nominally significant in {n_sig} of {len(summer)}"
table("Supplementary Data Table 10 | Calibration, quality-control, zoning and coverage sensitivity analyses (overall estimates).", ["Analysis", "Outcome", "Estimate", "Variant", "Value", "95% CI", "p"],
      [[r["analysis"], U[r["outcome"]], r["contrast"], "Primary analysis" if r["variant"] == "Final" else r["variant"], f(r["estimate"]), ci(r["lo"], r["hi"]), fp(r["p"])] for r in SO if not r["variant"].startswith("Leave out")],
      f"Leave-one-site-out results are in the CSV file; the summer 2025 D vs Not Graded temperature difference ranged from {min(lo_est):+.2f} to {max(lo_est):+.2f} °C and {sig_txt} leave-one-out fits.")
zd = {}
for r in SO:
    if r["analysis"] == "SVI overall" and r["variant"] in ("Final", "Zoning: mixed use merged with commercial (sensitivity)"):
        zd.setdefault(r["outcome"], []).append(float(r["estimate"]))
table("Supplementary Data Table 11 | Model rank, residual degrees of freedom and leverage of the primary site-level models.",
      ["Model", "Sites", "Parameters", "Rank", "Residual df", "Leverage, Site 14", "Maximum leverage, other sites"],
      [[r["model"], r["sites"], r["parameters"], r["rank"], r["residual_df"], f"{float(r['site14_leverage']):.2f}", f"{float(r['max_leverage_other']):.2f}"] for r in rd("verification_rank_leverage_df.csv")],
      "With four distinct zoning categories, Site 14 is the only Mixed-use site: its zoning coefficient is determined by that site alone (leverage 1), so the site is retained in the data and in all HOLC models "
      f"but does not inform the SVI coefficient. Merging Mixed use with Commercial (sensitivity) changes the SVI estimate by {abs(zd['pm25'][1] - zd['pm25'][0]):.2f} µg/m3 for PM2.5 and {abs(zd['pm10'][1] - zd['pm10'][0]):.2f} µg/m3 for PM10.")

# 9. NATIVE SUBSCRIPTS AND SUPERSCRIPTS (PM2.5, PM10, m3, km2, R2)
# ===========================================================================
def paragraphs():
    for p in doc.paragraphs:
        yield p
    for t in doc.tables:
        for r in t.rows:
            for c in r.cells:
                yield from c.paragraphs


seen = set()
pat = re.compile(r"(?<=PM)(2\.5|10)|(?<=m)(3)\b|(?<=km)(2)\b|(?<=R)(2)\b")
for p in paragraphs():
    if p._p in seen:
        continue
    seen.add(p._p)
    for r in list(p.runs):
        segs, pos = [], 0
        for m in pat.finditer(r.text):
            segs += [(r.text[pos:m.start()], None), (m.group(0), "sub" if m.group(1) else "sup")]
            pos = m.end()
        if not segs:
            continue
        segs.append((r.text[pos:], None))
        r.text = segs[0][0]
        anchor = r._r
        for s, k in segs[1:]:
            if not s:
                continue
            nr = copy.deepcopy(r._r); anchor.addnext(nr); anchor = nr
            run = Run(nr, p); run.text = s
            run.font.subscript = k == "sub"; run.font.superscript = k == "sup"

import os
os.makedirs("analysis/tables", exist_ok=True)
doc.save(DOCX)
print("saved", DOCX)
