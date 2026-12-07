from pathlib import Path
import matplotlib.pyplot as plt
import pandas as pd

ENERGIES_MEV = [
    0.010,
    0.015,
    0.020,
    0.030,
    0.050,
    0.100,
    0.200,
    0.500,
    1.000,
    1.500,
    2.000,
    4.000,
]

ORGAN_MASSES_G = {
    "thyroid": 18.0,
    "spleen": 180.0,
    "liver": 1800.0,
}

TWO_ORGAN_TARGET_MASSES_G = {
    "spleen_to_liver": 1800.0,
}

ICRP23_ST_AF = {
    "liver": [0.975, 0.902, 0.806, 0.540, 0.276, 0.166, 0.160, 0.161, 0.147, 0.136, 0.125, 0.102],
    "spleen": [0.947, 0.811, 0.625, 0.324, 0.126, 0.0733, 0.0752, 0.0781, 0.0713, 0.0656, 0.0618, 0.0475],
    "thyroid": [0.841, 0.574, 0.355, 0.145, 0.0474, 0.0282, 0.0325, 0.0304, 0.0302, 0.0284, 0.0257, 0.0206],
}

ICRP23_SPLEEN_TO_LIVER_AF = [
    1.30e-09,
    1.95e-09,
    7.69e-06,
    1.08e-03,
    5.30e-03,
    6.84e-03,
    6.64e-03,
    6.68e-03,
    6.39e-03,
    6.24e-03,
    5.92e-03,
    5.10e-03,
]

SINGLE_ORGANS = ("liver", "spleen", "thyroid")
TWO_ORGAN_CASES = ("spleen_to_liver",)


def _extract_f16_tally(lines, tally_number=16):
    in_tally = False
    after_cell_header = False

    for line in lines:
        stripped = line.strip()

        if stripped.startswith("1tally"):
            if in_tally:
                break
            parts = stripped.split()
            in_tally = (
                len(parts) >= 2
                and parts[0] == "1tally"
                and parts[1] == str(tally_number)
            )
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
                try:
                    value = float(parts[0])
                    rel_err = float(parts[1])
                    return value, rel_err
                except ValueError:
                    pass
            after_cell_header = False

    return None, None


def extract_outp_result(outp_path, energy_mev, mass_g):
    if not outp_path.is_file():
        return None, None, None

    lines = outp_path.read_text(errors="replace").splitlines()
    t_f16, rel_err = _extract_f16_tally(lines, tally_number=16)

    if t_f16 is None or energy_mev <= 0:
        return None, rel_err, None

    af = (t_f16 * mass_g) / energy_mev
    return t_f16, rel_err, af


def _parse_energy_from_dirname(dir_name):
    if not dir_name.startswith("e_"):
        return None
    try:
        return float(dir_name.removeprefix("e_"))
    except ValueError:
        return None


def _lookup_icrp_af(icrp_list, energy_mev):
    for e_ref, val in zip(ENERGIES_MEV, icrp_list):
        if abs(e_ref - energy_mev) < 1e-9:
            return val
    return None


def generate_organ_csv(organ_name, cases_dir, results_dir):
    mass_g = ORGAN_MASSES_G[organ_name]
    organ_cases_dir = cases_dir / organ_name
    icrp_list = ICRP23_ST_AF.get(organ_name)
    rows = []

    if organ_cases_dir.is_dir():
        for case_dir in sorted(p for p in organ_cases_dir.iterdir() if p.is_dir()):
            energy_mev = _parse_energy_from_dirname(case_dir.name)
            if energy_mev is None:
                continue

            t_f16, rel_err, af = extract_outp_result(
                case_dir / "outp",
                energy_mev=energy_mev,
                mass_g=mass_g,
            )
            icrp_af = _lookup_icrp_af(icrp_list, energy_mev) if icrp_list else None
            rel_diff_pct = (
                ((af - icrp_af) / icrp_af) * 100.0
                if af is not None and icrp_af not in (None, 0)
                else None
            )
            rows.append(
                {
                    "case": case_dir.name,
                    "energy_mev": energy_mev,
                    "mass_g": mass_g,
                    "f16_mev_per_g": t_f16,
                    "rel_error": rel_err,
                    "absorbed_fraction": af,
                    "icrp23_af": icrp_af,
                    "rel_diff_pct": rel_diff_pct,
                }
            )

    df = pd.DataFrame(rows)
    if not df.empty:
        df = df.sort_values("energy_mev").reset_index(drop=True)

    out_path = results_dir / f"af_{organ_name}.csv"
    df.to_csv(out_path, index=False)
    return df


def generate_two_organ_csv(case_name, cases_dir, results_dir):
    target_mass_g = TWO_ORGAN_TARGET_MASSES_G[case_name]
    case_root = cases_dir / case_name
    icrp_list = ICRP23_SPLEEN_TO_LIVER_AF if case_name == "spleen_to_liver" else None
    rows = []

    if case_root.is_dir():
        for run_dir in sorted(p for p in case_root.iterdir() if p.is_dir()):
            energy_mev = _parse_energy_from_dirname(run_dir.name)
            if energy_mev is None:
                continue

            t_f16, rel_err, af = extract_outp_result(
                run_dir / "outp",
                energy_mev=energy_mev,
                mass_g=target_mass_g,
            )
            icrp_af = _lookup_icrp_af(icrp_list, energy_mev) if icrp_list else None
            rel_diff_pct = (
                ((af - icrp_af) / icrp_af) * 100.0
                if af is not None and icrp_af not in (None, 0)
                else None
            )
            rows.append(
                {
                    "case": run_dir.name,
                    "energy_mev": energy_mev,
                    "target_mass_g": target_mass_g,
                    "f16_mev_per_g": t_f16,
                    "rel_error": rel_err,
                    "absorbed_fraction": af,
                    "icrp23_af": icrp_af,
                    "rel_diff_pct": rel_diff_pct,
                }
            )

    df = pd.DataFrame(rows)
    if not df.empty:
        df = df.sort_values("energy_mev").reset_index(drop=True)

    out_path = results_dir / f"af_{case_name}.csv"
    df.to_csv(out_path, index=False)
    return df


def generate_csvs(cases_dir, results_dir):
    results_dir.mkdir(parents=True, exist_ok=True)
    combined = []

    for organ in SINGLE_ORGANS:
        df = generate_organ_csv(organ, cases_dir, results_dir)
        if not df.empty:
            df_copy = df.copy()
            df_copy.insert(0, "organ", organ)
            combined.append(df_copy)

    if combined:
        all_df = pd.concat(combined, ignore_index=True)
        all_df.to_csv(results_dir / "af_all_organs.csv", index=False)

    for case_name in TWO_ORGAN_CASES:
        generate_two_organ_csv(case_name, cases_dir, results_dir)


def generate_organ_plot(organ_name, results_dir):
    csv_path = results_dir / f"af_{organ_name}.csv"
    if not csv_path.is_file():
        return

    df = pd.read_csv(csv_path)
    if df.empty:
        return

    plt.figure(figsize=(8, 5))
    plt.plot(df["energy_mev"], df["absorbed_fraction"], label=organ_name.capitalize())
    if "icrp23_af" in df.columns and df["icrp23_af"].notna().any():
        plt.plot(
            df["energy_mev"],
            df["icrp23_af"],
            linestyle="--",
            label=f"{organ_name.capitalize()} (ICRP-23)",
        )
    plt.xscale("log")
    plt.xlabel("Photon Energy (MeV)")
    plt.ylabel("Absorbed Fraction")
    plt.grid(True, which="both", linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / f"plot_af_{organ_name}.png", dpi=600)
    plt.close()


def generate_combined_plot(results_dir):
    csv_path = results_dir / "af_all_organs.csv"
    if not csv_path.is_file():
        return

    df = pd.read_csv(csv_path)
    if df.empty:
        return

    plt.figure(figsize=(8, 5))
    for organ in SINGLE_ORGANS:
        sub = df[df["organ"] == organ].sort_values("energy_mev")
        if not sub.empty:
            plt.plot(sub["energy_mev"], sub["absorbed_fraction"], label=organ.capitalize())

    plt.xscale("log")
    plt.xlabel("Photon Energy (MeV)")
    plt.ylabel("Absorbed Fraction")
    plt.grid(True, which="both", linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / "plot_af_comparison.png", dpi=600)
    plt.close()


def generate_two_organ_plot(case_name, results_dir):
    csv_path = results_dir / f"af_{case_name}.csv"
    if not csv_path.is_file():
        return

    df = pd.read_csv(csv_path)
    if df.empty:
        return

    plt.figure(figsize=(8, 5))
    plt.plot(df["energy_mev"], df["absorbed_fraction"], label="Spleen -> Liver")
    if "icrp23_af" in df.columns and df["icrp23_af"].notna().any():
        plt.plot(
            df["energy_mev"],
            df["icrp23_af"],
            linestyle="--",
            label="Spleen -> Liver (ICRP-23)",
        )
    plt.xscale("log")
    plt.yscale("log")
    plt.xlabel("Photon Energy (MeV)")
    plt.ylabel("Absorbed Fraction")
    plt.grid(True, which="both", linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / f"plot_af_{case_name}.png", dpi=600)
    plt.close()


def generate_plots(results_dir):
    for organ in SINGLE_ORGANS:
        generate_organ_plot(organ, results_dir)
    generate_combined_plot(results_dir)
    for case_name in TWO_ORGAN_CASES:
        generate_two_organ_plot(case_name, results_dir)


def generate_results(project_root=None):
    root = Path(__file__).resolve().parent if project_root is None else Path(project_root)
    cases_dir = root / "cases"
    results_dir = root / "results"
    generate_csvs(cases_dir, results_dir)
    generate_plots(results_dir)


if __name__ == "__main__":
    generate_results()
