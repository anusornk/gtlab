# GTLab cross-program comparison -- step 2b: GeneralizIT (Smith, Kline, and Kline 2025).
# Run from the GTLab folder:  python3 validation/programs/02_generalizit.py
# Needs:  pip install generalizit   (version 0.1.2 was used)
# Writes validation/programs/output/generalizit.csv with columns
#   dataset, quantity, source, value
# quantity = "vc" (variance component from Henderson's Method 1) or "coef_rel" / "coef_abs".
import contextlib, io, os, warnings
import pandas as pd
from generalizit import GeneralizIT

warnings.filterwarnings("ignore")
base = os.path.join("validation", "programs")
designs = {                      # GeneralizIT design strings; the letters match GTLab's facet letters
    "B4_Trandom": "p x (r:t)", "PIO_random": "p x i x o", "P_IinO": "p x (i:o)",
    "PinS_I": "(p:s) x i", "PIO_miss10": "p x i x o", "PIO_miss30": "p x i x o",
    "P_IinO_miss20": "p x (i:o)", "PinS_I_miss20": "(p:s) x i"}
objects = {"B4_Trandom": "p", "PIO_random": "p", "P_IinO": "p"}   # coefficients compared for these

rows = []
for ds, des in designs.items():
    d = pd.read_csv(os.path.join(base, "data", ds + ".csv"))
    d.columns = [c.lower() if c != "score" else c for c in d.columns]
    with contextlib.redirect_stdout(io.StringIO()):
        gt = GeneralizIT(d, des, "score")
        gt.calculate_anova()
        gt.calculate_g_coefficients()
    tab = gt.design.anova_table
    for src in tab.index:
        if src == "mean":
            continue
        rows.append((ds, "vc", src, float(tab.loc[src, "Variance"])))
    if ds in objects:
        g = gt.design.g_coeffs_table
        rows.append((ds, "coef_rel", objects[ds], float(g.loc[objects[ds], "rho^2"])))
        rows.append((ds, "coef_abs", objects[ds], float(g.loc[objects[ds], "phi^2"])))

os.makedirs(os.path.join(base, "output"), exist_ok=True)
pd.DataFrame(rows, columns=["dataset", "quantity", "source", "value"]).to_csv(
    os.path.join(base, "output", "generalizit.csv"), index=False)
print(f"{len(rows)} values written to validation/programs/output/generalizit.csv")
