from pathlib import Path
import re
import numpy as np
import pandas as pd

energies = [0.5, 1.0, 2.0, 3.0, 4.0, 6.0, 8.0, 10.0]
mfps = [1, 2, 4, 7, 10]

# Goldstein-Wilkins Buildup Factors for Lead (Slide 3)
GW_DATA = {
    0.5:  {1: 1.24, 2: 1.42, 4: 1.69, 7: 2.00, 10: 2.27},
    1.0:  {1: 1.37, 2: 1.69, 4: 2.26, 7: 3.02, 10: 3.74},
    2.0:  {1: 1.39, 2: 1.76, 4: 2.51, 7: 3.66, 10: 4.84},
    3.0:  {1: 1.34, 2: 1.68, 4: 2.43, 7: 3.75, 10: 5.30},
    4.0:  {1: 1.27, 2: 1.56, 4: 2.25, 7: 3.61, 10: 5.44},
    6.0:  {1: 1.18, 2: 1.40, 4: 1.97, 7: 3.34, 10: 5.69},
    8.0:  {1: 1.14, 2: 1.30, 4: 1.74, 7: 2.89, 10: 5.07},
    10.0: {1: 1.11, 2: 1.23, 4: 1.58, 7: 2.52, 10: 4.34},
}

# Taylor Coefficients for Lead (Slide 6): (A1, alpha1, alpha2)
TAYLOR_COEFFS = {
    0.5:  (1.677, -0.03084,  0.30941),
    1.0:  (2.984, -0.03503,  0.13486),
    2.0:  (5.421, -0.03482,  0.04379),
    3.0:  (5.580, -0.05422,  0.00611),
    4.0:  (3.897, -0.08468, -0.02383),
    6.0:  (0.926, -0.17860, -0.04635),
    8.0:  (0.368, -0.23691, -0.05684),
    10.0: (0.311, -0.24024, -0.02783),
}

# functions
def calc_taylor_dose(energy, mfps):
    a1, alpha1, alpha2 = TAYLOR_COEFFS[energy]
    a2 = 1.0 - a1
    return a1 * np.exp(-alpha1 * mfps) + a2 * np.exp(-alpha2 * mfps)


def parse_tally(energy: float, mfps: int, tally_num: int) -> dict:
    output_file = Path("cases") / f"E{energy:04.1f}MeV-{mfps:02d}mfp" / "outp"
    text = output_file.read_text(errors="ignore")

    matches = list(re.finditer(rf"1tally\s+{tally_num}\s+nps\s*=\s*(\d+)", text))
    last = matches[-1]
    nps = int(last.group(1))
    block = text[last.start():]

    bins = re.findall(r"^\s*\d+\.\d+E[+-]\d+\s+(\d+\.\d+E[+-]\d+)\s+(\d+\.\d+)", block, re.M)
    tot_match = re.search(r"^\s*total\s+(\d+\.\d+E[+-]\d+)\s+(\d+\.\d+)", block, re.M)

    coll_val, coll_err = map(float, bins[1])     # 0.01 to E_0 - 0.001
    uncoll_val, uncoll_err = map(float, bins[2]) # E_0 - 0.001 to 10.0
    tot_val, tot_err = map(float, tot_match.groups())

    tally_dict = {
        "nps": nps,
        "uncoll": uncoll_val,
        "total": tot_val,
        "rel_err": tot_err,
        "B": tot_val / uncoll_val,
    }

    return tally_dict


# running
rows = []
for energy in energies:
    for mfp in mfps:
        f14 = parse_tally(energy, mfp, 14)
        f24 = parse_tally(energy, mfp, 24)

        b_gw = GW_DATA[energy][mfp]
        b_taylor = calc_taylor_dose(energy, mfp)

        rows.append({
            "Energy_MeV": energy,
            "mfp": mfp,
            "nps": f14["nps"],
            "F14_err": f14["rel_err"],
            "F24_err": f24["rel_err"],
            "B_Air": f14["B"],
            "B_Tissue": f24["B"],
            "B_GW": b_gw,
            "B_Taylor": b_taylor,
            "RelDiff_Air_GW_%": 100 * (f14["B"] - b_gw) / b_gw,
            "RelDiff_Tis_GW_%": 100 * (f24["B"] - b_gw) / b_gw,
            "RelDiff_Air_Tay_%": 100 * (f14["B"] - b_taylor) / b_taylor,
            "RelDiff_Tis_Tay_%": 100 * (f24["B"] - b_taylor) / b_taylor,
        })

df = pd.DataFrame(rows)
df.to_csv("buildup_results.csv", index=False)
#print(df.to_string(index=False))
