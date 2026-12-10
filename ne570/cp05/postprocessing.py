from pathlib import Path
import matplotlib.pyplot as plt
import pandas as pd

ESTIMATOR_KEYS = {
    "collision": ("k_col", "k_col_std"),
    "absorption": ("k_abs", "k_abs_std"),
    "track length": ("k_tl", "k_tl_std"),
}


def _extract_title(lines):
    for line in lines:
        stripped = line.lstrip()
        if stripped.startswith("1-"):
            return stripped[2:].strip()
    return None


def _extract_keff(lines):
    result = {
        "keff": None,
        "keff_std": None,
        "k_col": None,
        "k_col_std": None,
        "k_abs": None,
        "k_abs_std": None,
        "k_tl": None,
        "k_tl_std": None,
    }

    in_avg_table = False

    for line in lines:
        lower = line.lower()

        if "the final estimated combined collision/absorption/track-length keff =" in lower:
            after_eq = line.split("=", 1)[1].split()
            if after_eq:
                try:
                    result["keff"] = float(after_eq[0])
                except ValueError:
                    pass

            marker = "standard deviation of"
            if marker in lower:
                after_std = line[lower.index(marker) + len(marker):].split()
                if after_std:
                    try:
                        result["keff_std"] = float(after_std[0])
                    except ValueError:
                        pass
            continue

        if "the estimated average keffs, one standard deviations" in lower:
            in_avg_table = True
            continue

        if not in_avg_table:
            continue

        stripped = line.strip()
        if not stripped:
            continue

        lower_stripped = stripped.lower()
        if lower_stripped.startswith("col/abs/trk len") or lower_stripped.startswith("if the largest"):
            in_avg_table = False
            continue

        for label, (val_key, std_key) in ESTIMATOR_KEYS.items():
            if lower_stripped.startswith(label):
                parts = stripped[len(label):].split()
                if len(parts) >= 2:
                    try:
                        result[val_key] = float(parts[0])
                        result[std_key] = float(parts[1])
                    except ValueError:
                        pass
                break

    return result


def extract_outp_result(outp_path):
    if not outp_path.is_file():
        return None

    lines = outp_path.read_text(errors="replace").splitlines()
    data = _extract_keff(lines)
    data["title"] = _extract_title(lines)
    return data


def _natural_sort_key(text):
    parts = []
    buf = ""
    is_num = False

    for ch in text:
        if ch.isdigit():
            if not is_num and buf:
                parts.append(buf.lower())
                buf = ""
            buf += ch
            is_num = True
        else:
            if is_num and buf:
                parts.append(int(buf))
                buf = ""
            buf += ch
            is_num = False

    if buf:
        parts.append(int(buf) if is_num else buf.lower())

    return parts


def _iter_case_dirs(cases_dir):
    if not cases_dir.is_dir():
        return []
    outp_files = [p for p in cases_dir.rglob("outp") if p.is_file()]
    case_dirs = [p.parent for p in outp_files]
    return sorted(case_dirs, key=lambda p: _natural_sort_key(str(p.relative_to(cases_dir))))


def generate_csvs(cases_dir, results_dir):
    results_dir.mkdir(parents=True, exist_ok=True)
    rows = []

    for case_dir in _iter_case_dirs(cases_dir):
        rel_case = case_dir.relative_to(cases_dir).as_posix()
        res = extract_outp_result(case_dir / "outp")
        if res is None:
            continue

        keff = res["keff"]
        keff_std = res["keff_std"]
        rel_error = (keff_std / keff) if (keff not in (None, 0) and keff_std is not None) else None

        rows.append(
            {
                "case": rel_case,
                "title": res["title"],
                "keff": keff,
                "keff_std": keff_std,
                "rel_error": rel_error,
                "k_col": res["k_col"],
                "k_col_std": res["k_col_std"],
                "k_abs": res["k_abs"],
                "k_abs_std": res["k_abs_std"],
                "k_tl": res["k_tl"],
                "k_tl_std": res["k_tl_std"],
            }
        )

    df = pd.DataFrame(rows)
    out_path = results_dir / "keff_results.csv"
    df.to_csv(out_path, index=False)
    return df


def generate_keff_plot(results_dir):
    csv_path = results_dir / "keff_results.csv"
    if not csv_path.is_file():
        return

    df = pd.read_csv(csv_path)
    if df.empty or df["keff"].isna().all():
        return

    x = range(len(df))
    plt.figure(figsize=(8, 5))
    plt.errorbar(
        x,
        df["keff"],
        yerr=df["keff_std"],
        fmt="o",
        capsize=4,
        label=r"Combined $k_{\mathrm{eff}} \pm 1\sigma$",
    )
    plt.axhline(1.0, color="black", linestyle="--", linewidth=1, label=r"$k_{\mathrm{eff}} = 1.0$")
    plt.xticks(list(x), df["case"], rotation=45, ha="right")
    plt.xlabel("Case")
    plt.ylabel(r"$k_{\mathrm{eff}}$")
    plt.grid(True, which="both", linestyle="--", alpha=0.5)
    plt.legend()
    plt.tight_layout()
    plt.savefig(results_dir / "plot_keff.png", dpi=600)
    plt.close()


def generate_plots(results_dir):
    generate_keff_plot(results_dir)


def generate_results(project_root=None):
    root = Path(__file__).resolve().parent if project_root is None else Path(project_root)
    cases_dir = root / "cases"
    results_dir = root / "results"
    generate_csvs(cases_dir, results_dir)
    generate_plots(results_dir)


if __name__ == "__main__":
    generate_results()
