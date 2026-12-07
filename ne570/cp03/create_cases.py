import numpy as np
from pathlib import Path
import shutil

"""
# Cf-252 Shielding Optimization

## constants
- 3.0 g Cf-252 source (2.3e12 n/s/g -> Sn = 6.9e12 n/s, Sp = 1.523e13 p/s)
- 25 cm center-to-center from source (-5 cm) to detector (20 cm)
- 6.0 in. (15.24 cm) total two-region slab shield thickness

## simulations
Materials:
    - Pb (Lead)
    - Poly (Polyethylene)
Coarse sweep:
    - 0.0 to 6.0 in. in 1.0 in. increments

## things to change
1. MAT_1 / RHO_1: front shield layer material ID and atom density
2. MAT_2 / RHO_2: back shield layer material ID and atom density
3. INTERFACE_CM: boundary plane between layer 1 and layer 2 (in cm)
"""

# constants and input parameters
IN_TO_CM = 2.54
TOTAL_THICKNESS_IN = 6.0

material_dict = {
    "Pb": {"id": "2", "rho": "0.032965307"},
    "Poly": {"id": "3", "rho": "0.1191079"},
}


# functions
def update_mcnp_input(
    case_path, replacements, template_name="input.in"
):
    input_file = case_path / template_name

    content = input_file.read_text()
    for placeholder, value in replacements.items():
        content = content.replace(placeholder, value)

    input_file.write_text(content)


def create_case(
    first_material, first_thickness, template_dir="template", cases_dir="cases"
):
    template_path = Path(template_dir)
    cases_path = Path(cases_dir)

    second_material = "Poly" if first_material == "Pb" else "Pb"
    second_thickness = TOTAL_THICKNESS_IN - first_thickness

    case_name = f"{first_material}{first_thickness:.2f}in{second_material}{second_thickness:.2f}in"
    output_path = cases_path / case_name

    if output_path.exists():
        shutil.rmtree(output_path)

    shutil.copytree(template_path, output_path)

    # avoid zero-volume cells when one layer is 0.0 in.
    if first_thickness == 0.0:
        interface_cm = (TOTAL_THICKNESS_IN / 2.0) * IN_TO_CM
        mat1 = material_dict[second_material]
        mat2 = material_dict[second_material]
    elif second_thickness == 0.0:
        interface_cm = (TOTAL_THICKNESS_IN / 2.0) * IN_TO_CM
        mat1 = material_dict[first_material]
        mat2 = material_dict[first_material]
    else:
        interface_cm = first_thickness * IN_TO_CM
        mat1 = material_dict[first_material]
        mat2 = material_dict[second_material]

    input_replacements = {
        "MAT_1": mat1["id"],
        "RHO_1": mat1["rho"],
        "MAT_2": mat2["id"],
        "RHO_2": mat2["rho"],
        "INTERFACE_CM": f"{interface_cm:.4f}",
    }

    update_mcnp_input(output_path / "coupled", input_replacements)
    update_mcnp_input(output_path / "photon", input_replacements)

    print(f"!!! Successfully created case `{case_name}` !!!")


# running
# COARSE SWEEP
#materials = ["Pb", "Poly"]
#thicknesses = [0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0]  # inches

# FINE SWEEP
materials = ["Poly"]
thicknesses = np.linspace(4, 5.5, 16)

for material in materials:
    for thickness in thicknesses:
        create_case(material, thickness)
