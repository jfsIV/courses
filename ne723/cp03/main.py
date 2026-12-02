import argparse
import numpy as np
from pathlib import Path
import time

# module imports
from input_files import test_a, test_b, test_c
import mesh_builder
import output_manager
import plots
import quadrature
import solvers

PROBLEMS = {
    "a": test_a,
    "b": test_b,
    "c": test_c,
}


def parse_args():
    parser = argparse.ArgumentParser(
        description="Multi-level, multi-group QD k-eigenvalue solver."
    )
    parser.add_argument(
        "--test",
        choices=sorted(PROBLEMS.keys()),
        default=None,
        help="Test case letter ('a', 'b', 'c'). Defaults to all test cases.",
    )
    parser.add_argument(
        "--mode",
        choices=["calc", "plot"],
        default=None,
        help="Execution mode ('calc' or 'plot'). Defaults to running both in order.",
    )
    return parser.parse_args()


def normalize_fundamental_mode(results_dict, mesh_dict):
    phi_avg = results_dict["phi_avg"]   # shape: (n_cells, n_groups)
    dx = mesh_dict["cell_widths"]       # shape: (n_cells,)
    domain_width = float(mesh_dict["cell_edges"][-1] - mesh_dict["cell_edges"][0])

    norm_factor = (1.0 / domain_width) * float(np.sum(phi_avg.T @ dx))
    scale = 1.0 / norm_factor

    for key in (
        "phi_avg", "phi_edge", "J_edge", "psi_avg",
        "psi_edge", "phi_tot_avg", "J_tot_edge",
    ):
        if key in results_dict and results_dict[key] is not None:
            results_dict[key] = results_dict[key] * scale
    results_dict["norm_scale"] = scale
    return results_dict


def main(test_name, execution_mode):
    if test_name not in PROBLEMS:
        raise ValueError(f"Unsupported test case '{test_name}'. Choose from {sorted(PROBLEMS.keys())}.")
    if execution_mode not in ["calc", "plot"]:
        raise ValueError(f"Unsupported execution mode '{execution_mode}'. Use mode = ['calc', 'plot'].")

    problem = PROBLEMS[test_name]
    start_time = time.time()

    base_results_dir = Path("results")
    results_dir = base_results_dir / f"{problem.problem_name}"

    if execution_mode == "plot":
        print("\n!!! Executing in `PLOT` !!!")

        if not results_dir.exists():
            msg = (
                f"Directory '{results_dir}' does not exist! "
                "Run the current case in 'calc' mode before executing 'plot' mode."
            )
            raise FileNotFoundError(msg)

        loaded_data = output_manager.load_results(results_dir)
        print(f"\n    Generating plots in results dir '{results_dir}'")
        plots.generate_report_plots(loaded_data, results_dir)
        print(f"\n!!! `PLOT` Execution of `{problem.problem_name}` Complete !!!")
        return

    # execution_mode == "calc"
    if results_dir.exists():
        print(f"XXX WARNING XXX The directory '{results_dir}' already exists!")
        print("Removing all files in this directory and running again.")
        for item in results_dir.iterdir():
            if item.is_file() or item.is_symlink():
                item.unlink()

    results_dir.mkdir(parents=True, exist_ok=True)
    log_name = results_dir / f"{problem.problem_name}.log"

    print("\n!!! Executing in `CALC` !!!")
    with open(log_name, "w") as log_file:
        output_manager.print_problem_setup(problem, log_file)

        mesh_dict = mesh_builder.discretize_space(problem)
        quad_dict = quadrature.discretize_angle(problem)

        msg = "Problem setup complete"
        output_manager.log_time(start_time, msg, log_file)

        msg = "\nBeginning Multi-Level Multi-Group QD k-Eigenvalue Solve"
        output_manager.log_msg(msg, log_file)

        results_dict = solvers.ml_mg_qd_solver(
            problem, mesh_dict, quad_dict, log_file
        )
        results_dict = normalize_fundamental_mode(results_dict, mesh_dict)

        msg = "Completed Multi-Level Multi-Group QD k-Eigenvalue Solve"
        output_manager.log_time(start_time, msg, log_file)

        msg = "\nExporting Results"
        output_manager.log_msg(msg, log_file)

        output_manager.save_results(problem, results_dict, results_dir)

    print(f"\n!!! `CALC` Execution of `{problem.problem_name}` Complete !!!")
    return


if __name__ == "__main__":
    args = parse_args()
    tests_to_run = [args.test] if args.test is not None else sorted(PROBLEMS.keys())
    modes_to_run = [args.mode] if args.mode is not None else ["calc", "plot"]

    for test_id in tests_to_run:
        for mode in modes_to_run:
            main(test_id, mode)
