from pathlib import Path
import subprocess
import sys

MCNP_ENV_PATH = Path("/home/jfs/.config/mcnp/mcnp631.bash")
CORES = "14"


def get_sourced_env(script_path):
    cmd = f"source {script_path} && env"
    output = subprocess.check_output(cmd, shell=True, executable="/bin/bash")

    env_dict = {}
    for line in output.decode("utf-8").splitlines():
        if "=" in line:
            key, value = line.split("=", 1)
            env_dict[key] = value
    return env_dict


def run_case_dir(case_dir):
    input_file = case_dir / "input.in"
    outp_file = case_dir / "outp"

    if not input_file.is_file():
        return

    if outp_file.exists():
        print(f"Skipping {case_dir}: 'outp' already exists.")
        return

    runner_script = case_dir / "run_case.py"
    print(f"Running {case_dir}...")

    if runner_script.is_file():
        result = subprocess.run(
            [sys.executable, str(runner_script)],
            cwd=case_dir,
            check=False,
        )
    else:
        run_env = get_sourced_env(MCNP_ENV_PATH)
        run_env["OMP_NUM_THREADS"] = CORES
        cmd = [
            "nice", "-n", "14", "mcnp6",
            "i=input.in", "o=outp", "tasks", CORES,
        ]
        result = subprocess.run(cmd, cwd=case_dir, env=run_env, check=False)

    if result.returncode != 0:
        print(f"Warning: {case_dir} exited with code {result.returncode}.")


def run_all_cases(cases_dir):
    for input_path in sorted(cases_dir.rglob("input.in")):
        run_case_dir(input_path.parent)


if __name__ == "__main__":
    project_root = Path(__file__).resolve().parent
    run_all_cases(project_root / "cases")
