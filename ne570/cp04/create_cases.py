from pathlib import Path
import shutil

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

CASES = ("spleen_to_liver",)
PLACEHOLDER = "SOURCE_ENERGY"


def render_input_text(template_text, energy_mev, placeholder=PLACEHOLDER):
    return template_text.replace(placeholder, f"{energy_mev:.3f}")


def create_case_energy_runs(
    case_name,
    templates_root="templates",
    cases_root="cases",
    energies=ENERGIES_MEV,
    clean_existing=True,
):
    templates_path = Path(templates_root)
    template_file = templates_path / case_name / "input.in"
    case_runner_template = templates_path / "run_case.py"

    if not template_file.is_file():
        print(f"[Error] Missing template '{template_file}'")
        return

    if not case_runner_template.is_file():
        print(f"[Error] Missing case runner '{case_runner_template}'")
        return

    template_text = template_file.read_text()
    runner_text = case_runner_template.read_text()
    out_case_dir = Path(cases_root) / case_name

    for energy in energies:
        run_dir = out_case_dir / f"e_{energy:.3f}"

        if run_dir.exists() and clean_existing:
            shutil.rmtree(run_dir)
        run_dir.mkdir(parents=True, exist_ok=True)

        (run_dir / "input.in").write_text(render_input_text(template_text, energy))
        (run_dir / "run_case.py").write_text(runner_text)

    print(f"Created {len(energies)} energy runs in '{out_case_dir}'.")


def create_all_cases(
    templates_root="templates",
    cases_root="cases",
    case_names=CASES,
    energies=ENERGIES_MEV,
):
    for case_name in case_names:
        create_case_energy_runs(
            case_name=case_name,
            templates_root=templates_root,
            cases_root=cases_root,
            energies=energies,
        )


if __name__ == "__main__":
    project_root = Path(__file__).resolve().parent
    create_all_cases(
        templates_root=project_root / "templates",
        cases_root=project_root / "cases",
    )
