from matplotlib import pyplot as plt
from pathlib import Path
import pandas as pd


SOURCE_RATE = 3.0 * 2.3e12  # 3 g Cf-252 * 2.3e12 n/s/g
NEUTRON_DOSE_FACTOR = 3.6e9  # Gy-m2 -> Rad/hr


def _extract_tally_total(lines, tally_number):
    in_tally = False
    after_cell_header = False

    for line in lines:
        stripped = line.strip()

        if stripped.startswith("1tally"):
            if in_tally:
                break
            parts = stripped.split()
            in_tally = len(parts) >= 2 and parts[0] == "1tally" and parts[1] == str(tally_number)
            after_cell_header = False
            continue

        if not in_tally:
            continue

        if stripped.startswith("cell"):
            after_cell_header = True
            continue

        if after_cell_header and stripped:
            parts = stripped.split()
            if len(parts) >= 2:
                return float(parts[0])
            after_cell_header = False

        if stripped.lower().startswith("total"):
            parts = stripped.split()
            if len(parts) >= 2:
                return float(parts[1])

    return None


def extract_outp_result(outp_path):
    if not outp_path.is_file():
        return None

    lines = outp_path.read_text(errors="replace").splitlines()
    photon_tally = _extract_tally_total(lines, 14)
    neutron_tally = _extract_tally_total(lines, 24)

    total_dose_rate = 0.0
    found_any = False

    if photon_tally is not None:
        total_dose_rate += photon_tally * SOURCE_RATE
        found_any = True

    if neutron_tally is not None:
        total_dose_rate += neutron_tally * NEUTRON_DOSE_FACTOR * SOURCE_RATE
        found_any = True

    return total_dose_rate if found_any else None


def generate_pb_csv(cases_dir, results_dir):
    rows = []
    for case_dir in sorted(cases_dir.glob("Pb*")):
        if not case_dir.is_dir():
            continue

        pb_thickness, poly_thickness = case_dir.name.removeprefix("Pb").split("inPoly", maxsplit=1)
        coupled_dose = extract_outp_result(case_dir / "coupled" / "outp")
        photon_dose = extract_outp_result(case_dir / "photon" / "outp")
        total_dose = (
            coupled_dose + photon_dose
            if coupled_dose is not None and photon_dose is not None
            else None
        )
        rows.append(
            {
                "case": case_dir.name,
                "lead_in": float(pb_thickness),
                "poly_in": float(poly_thickness.removesuffix("in")),
                "coupled_dose": coupled_dose,
                "photon_dose": photon_dose,
                "total_dose": total_dose,
            }
        )

    df = pd.DataFrame(rows)
    if not df.empty:
        df = df.sort_values(["lead_in", "poly_in"]).reset_index(drop=True)

    out_path = results_dir / "table_lead_first.csv"
    df.to_csv(out_path, index=False)


def generate_poly_csv(cases_dir, results_dir):
    rows = []
    for case_dir in sorted(cases_dir.glob("Poly*")):
        if not case_dir.is_dir():
            continue

        poly_thickness, pb_thickness = case_dir.name.removeprefix("Poly").split("inPb", maxsplit=1)
        coupled_dose = extract_outp_result(case_dir / "coupled" / "outp")
        photon_dose = extract_outp_result(case_dir / "photon" / "outp")
        total_dose = (
            coupled_dose + photon_dose
            if coupled_dose is not None and photon_dose is not None
            else None
        )
        rows.append(
            {
                "case": case_dir.name,
                "poly_in": float(poly_thickness),
                "lead_in": float(pb_thickness.removesuffix("in")),
                "coupled_dose": coupled_dose,
                "photon_dose": photon_dose,
                "total_dose": total_dose,
            }
        )

    df = pd.DataFrame(rows)
    if not df.empty:
        df = df.sort_values(["poly_in", "lead_in"]).reset_index(drop=True)

    out_path = results_dir / "table_poly_first.csv"
    df.to_csv(out_path, index=False)


def generate_csvs(cases_dir, results_dir):
    results_dir.mkdir(parents=True, exist_ok=True)
    generate_pb_csv(cases_dir, results_dir)
    generate_poly_csv(cases_dir, results_dir)


def generate_pb_plot(results_dir):
    df = pd.read_csv(results_dir / "table_lead_first.csv")

    plt.figure(figsize=(8, 5))
    plt.plot(df["lead_in"], df["total_dose"], label="Total Dose Rate")
    plt.plot(df["lead_in"], df["photon_dose"], linestyle="--", label="Photon Dose Rate")
    plt.plot(df["lead_in"], df["coupled_dose"], linestyle="-.", label="Coupled (Neutron) Dose Rate")

    plt.xlabel("Lead Thickness (in)")
    plt.ylabel("Dose Rate (Rad/hr)")
    plt.grid(True, linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / "plot_lead_first.png", dpi=600)
    plt.close()


def generate_poly_plot(results_dir):
    df = pd.read_csv(results_dir / "table_poly_first.csv")

    plt.figure(figsize=(8, 5))
    plt.plot(df["poly_in"], df["total_dose"], label="Total Dose Rate")
    plt.plot(df["poly_in"], df["photon_dose"], linestyle="--", label="Photon Dose Rate")
    plt.plot(df["poly_in"], df["coupled_dose"], linestyle="-.", label="Coupled (Neutron) Dose Rate")

    plt.xlabel("Poly Thickness (in)")
    plt.ylabel("Dose Rate (Rad/hr)")
    plt.grid(True, linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / "plot_poly_first.png", dpi=600)
    plt.close()

def generate_plots(results_dir):
    generate_pb_plot(results_dir)
    generate_poly_plot(results_dir)


def generate_results(project_root=None):
    root = Path(__file__).resolve().parent if project_root is None else Path(project_root)
    cases_dir = root / "cases"
    results_dir = root / "results"
    generate_csvs(cases_dir, results_dir)
    generate_plots(results_dir)


if __name__ == "__main__":
    generate_results()
