from pathlib import Path
import subprocess
import sys

SUBDIRS = ["coupled", "photon"]


def run_all_subcases():
    base_dir = Path(__file__).resolve().parent

    for sub in SUBDIRS:
        sub_dir = base_dir / sub
        script_path = sub_dir / "run-case.py"
        if not script_path.exists():
            print(f"[Error] Missing {script_path}")
            continue
        print(f"=== Running {base_dir.name}/{sub} ===")
        subprocess.run([sys.executable, str(script_path)], cwd=sub_dir, check=True)


run_all_subcases()
