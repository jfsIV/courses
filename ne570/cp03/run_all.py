from pathlib import Path
import subprocess
import sys


def run_subcases(cases_dir: Path):
    subcase_names = ("coupled", "photon")

    for sub_name in subcase_names:
        for subcase_dir in sorted(cases_dir.glob(f"*/{sub_name}")):
            if not subcase_dir.is_dir():
                continue

            label = f"{subcase_dir.parent.name}/{subcase_dir.name}"
            if (subcase_dir / "outp").exists():
                print(f"Skipping {label}: 'outp' already exists.")
                continue

            print(f"Running {label}...")
            result = subprocess.run(
                [sys.executable, str(subcase_dir / "run_case.py")],
                cwd=subcase_dir,
                check=False,
            )
            if result.returncode != 0:
                print(f"Warning: {label} exited with code {result.returncode}.")


if __name__ == "__main__":
    project_root = Path(__file__).resolve().parent
    cases_dir = project_root / "cases"
    run_subcases(cases_dir)
