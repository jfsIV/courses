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

ORGAN_MASSES_G = {
    "thyroid": 18.0,
    "spleen": 180.0,
    "liver": 1800.0,
}

PLACEHOLDER = "SOURCE_ENERGY"


def render_input_text(template_text, energy_mev, placeholder=PLACEHOLDER):
    return template_text.replace(placeholder, f"{energy_mev:.3f}")


def create_organ_energy_cases(
    organ_name,
    cases_root="cases",
    energies=ENERGIES_MEV,
    clean_existing=True,
):
    cases_path = Path(cases_root)
    organ_dir = cases_path / organ_name
    template_file = organ_dir / "input.in"

    if not template_file.is_file():
        print(f"[Error] Missing template '{template_file}'")
        return

    template_text = template_file.read_text()

    for energy in energies:
        energy_tag = f"e_{energy:.3f}"
        run_dir = organ_dir / energy_tag

        if run_dir.exists() and clean_existing:
            shutil.rmtree(run_dir)
        run_dir.mkdir(parents=True, exist_ok=True)

        rendered = render_input_text(template_text, energy)
        (run_dir / "input.in").write_text(rendered)

    print(f"Created {len(energies)} energy cases under '{organ_dir}'.")


def create_all_cases(cases_root="cases", organs=("liver", "spleen", "thyroid"), energies=ENERGIES_MEV):
    for organ in organs:
        create_organ_energy_cases(
            organ_name=organ,
            cases_root=cases_root,
            energies=energies,
        )


if __name__ == "__main__":
    project_root = Path(__file__).resolve().parent
    create_all_cases(cases_root=project_root / "cases")
