from pathlib import Path
import time
import numpy as np


def print_problem_setup(problem, log_file):
    lines = [
        "=" * 60,
        f"INITIALIZING SOLVER FOR '{problem.problem_name}'",
        "=" * 60,
        f"  Region Boundaries:         {getattr(problem, 'region_boundaries', None)}",
        f"  Region Materials:          {getattr(problem, 'region_materials', None)}",
        f"  Delta xs:                  {getattr(problem, 'delta_xs', None)}",
        f"  Left Boundary Condition:   {getattr(problem, 'left_bc', None)}",
        f"  Right Boundary Condition:  {getattr(problem, 'right_bc', None)}",
        f"  Legendre Order (S_N):      {getattr(problem, 'legendre_order', None)}",
        f"  Outer Tols (k, phi_r, a):  "
        f"({getattr(problem, 'outer_tol_k', None)}, "
        f"{getattr(problem, 'outer_tol_phi_rel', None)}, "
        f"{getattr(problem, 'outer_tol_phi_abs', None)})",
        f"  Inner Tols (k, phi_r, a):  "
        f"({getattr(problem, 'inner_tol_k', None)}, "
        f"{getattr(problem, 'inner_tol_phi_rel', None)}, "
        f"{getattr(problem, 'inner_tol_phi_abs', None)})",
    ]

    for line in lines:
        log_msg(line, log_file)
    return


def log_msg(msg, file_obj):
    print(msg)
    file_obj.write(msg + "\n")
    return


def log_time(start_time, msg, file_obj):
    elapsed_time = time.time() - start_time
    full_msg = f"{msg} (Elapsed Time: {elapsed_time:.4f} seconds)"
    log_msg(full_msg, file_obj)
    return


def save_results(problem, results_dict, results_dir):
    results_dir = Path(results_dir)
    problem_name = problem.problem_name

    # binary for --mode plot
    np.savez(results_dir / f"{problem_name}_results.npz", **results_dict)

    # individual formatted output files
    save_cell_average_quantities(results_dir, problem_name, results_dict)
    save_cell_edge_quantities(results_dir, problem_name, results_dict)
    save_convergence_summary(results_dir, problem_name, results_dict)
    save_spatial_point_tables(results_dir, problem_name, results_dict)
    return


def load_results(results_dir):
    results_path = Path(results_dir)
    npz_files = sorted(results_path.glob("*_results.npz"))
    if not npz_files:
        raise FileNotFoundError(f"No '*_results.npz' file found in '{results_path}'.")

    with np.load(npz_files[0], allow_pickle=True) as data:
        loaded = {key: data[key] for key in data.files}

    if "k" in loaded and np.ndim(loaded["k"]) == 0:
        loaded["k"] = float(loaded["k"])
    if "n_iterations" in loaded and np.ndim(loaded["n_iterations"]) == 0:
        loaded["n_iterations"] = int(loaded["n_iterations"])

    return loaded


def save_cell_average_quantities(results_dir, problem_name, results_dict):
    x_i = results_dict["cell_centers"]
    phi_g = results_dict["phi_avg"]          # (n_cells, n_groups)
    phi_tot = results_dict["phi_tot_avg"]    # (n_cells,)
    n_cells, n_groups = phi_g.shape

    out_file = results_dir / f"{problem_name}_cell_averages.txt"
    with open(out_file, "w") as f:
        f.write(f"CELL-AVERAGE SCALAR FLUXES FOR {problem_name}\n")
        header = f"{'i':<8s}{'x_i (cm)':<18s}{'phi_tot_i':<18s}" + "".join(
            f"{f'phi_g{g+1}_i':<18s}" for g in range(n_groups)
        )
        f.write(header + "\n")
        for i in range(n_cells):
            row = f"{i + 1:<8d}{x_i[i]:<18.7e}{phi_tot[i]:<18.7e}" + "".join(
                f"{phi_g[i, g]:<18.7e}" for g in range(n_groups)
            )
            f.write(row + "\n")
    return


def save_cell_edge_quantities(results_dir, problem_name, results_dict):
    x_edge = results_dict["cell_edges"]
    phi_edge_g = results_dict["phi_edge"]    # (n_cells + 1, n_groups)
    J_edge_g = results_dict["J_edge"]        # (n_cells + 1, n_groups)
    J_tot_edge = results_dict["J_tot_edge"]  # (n_cells + 1,)
    n_edges, n_groups = J_edge_g.shape

    out_file = results_dir / f"{problem_name}_cell_edges.txt"
    with open(out_file, "w") as f:
        f.write(f"CELL-EDGE CURRENTS AND FLUXES FOR {problem_name}\n")
        header = (
            f"{'edge':<8s}{'x_edge (cm)':<18s}{'J_tot_edge':<18s}"
            + "".join(f"{f'J_g{g+1}_edge':<18s}" for g in range(n_groups))
            + "".join(f"{f'phi_g{g+1}_edge':<18s}" for g in range(n_groups))
        )
        f.write(header + "\n")
        for idx in range(n_edges):
            row = (
                f"{idx + 1:<8d}{x_edge[idx]:<18.7e}{J_tot_edge[idx]:<18.7e}"
                + "".join(f"{J_edge_g[idx, g]:<18.7e}" for g in range(n_groups))
                + "".join(f"{phi_edge_g[idx, g]:<18.7e}" for g in range(n_groups))
            )
            f.write(row + "\n")
    return


def save_convergence_summary(results_dir, problem_name, results_dict):
    k_val = float(results_dict["k"])
    n_iter = int(results_dict["n_iterations"])
    outer_iters = results_dict["outer_iterations"]
    inner_iters = results_dict["inner_iterations"]
    k_hist = results_dict["k_history"]
    l_inf_hist = results_dict["l_inf_history"]

    out_file = results_dir / f"{problem_name}_convergence_and_summary.txt"
    with open(out_file, "w") as f:
        f.write(f"CONVERGENCE SUMMARY FOR {problem_name}\n")
        f.write("=" * 72 + "\n")
        f.write(f"Converged Multiplication Factor k:  {k_val:.7e}\n")
        f.write(f"Total Outer Iterations (s):        {n_iter:d}\n")
        f.write("=" * 72 + "\n\n")
        f.write(
            f"{'s':<8s}{'M_s':<8s}{'k^(s)':<18s}{'||phi^(s)-phi^(s-1)||_inf':<24s}\n"
        )
        for idx in range(len(outer_iters)):
            s_idx = int(outer_iters[idx])
            m_s = int(inner_iters[idx])
            f.write(f"{s_idx:<8d}{m_s:<8d}{k_hist[idx]:<18.7e}{l_inf_hist[idx]:<24.7e}\n")
    return


def _interp_1d_rows(x_coords, values_2d, x_target):
    """Linearly interpolate each column/group of a (n_pts, n_groups) array at x_target."""
    n_groups = values_2d.shape[1]
    out = np.zeros(n_groups)
    for g in range(n_groups):
        out[g] = np.interp(x_target, x_coords, values_2d[:, g])
    return out


def save_spatial_point_tables(results_dir, problem_name, results_dict):
    x_edge = results_dict["cell_edges"]
    phi_edge_g = results_dict["phi_edge"]  # (n_cells + 1, n_groups)
    J_edge_g = results_dict["J_edge"]      # (n_cells + 1, n_groups)
    n_groups = phi_edge_g.shape[1]

    if problem_name == "test_a":
        target_xs = [0.0, 0.54]
    if problem_name in ["test_b", "test_c"]:
        target_xs = [0.63, 9.45, 10.71, 19.53]
    if problem_name not in ["test_a", "test_b", "test_c"]:
        target_xs = []

    out_file = results_dir / f"{problem_name}_point_tables.txt"
    with open(out_file, "w") as f:
        f.write(f"GROUP FLUX AND CURRENT TABLES AT SPECIFIED POSITIONS FOR {problem_name}\n")
        f.write("=" * 80 + "\n\n")

        f.write("Table: Group Scalar Flux phi_g vs Group g\n")
        header_phi = f"{'g':<8s}" + "".join(f"{f'x={xt:.7e}':<20s}" for xt in target_xs)
        f.write(header_phi + "\n")
        phi_cols = [_interp_1d_rows(x_edge, phi_edge_g, xt) for xt in target_xs]
        for g in range(n_groups):
            row = f"{g + 1:<8d}" + "".join(f"{col[g]:<20.7e}" for col in phi_cols)
            f.write(row + "\n")

        if problem_name in ["test_b", "test_c"]:
            f.write("\nTable: Group Current J_g vs Group g\n")
            header_j = f"{'g':<8s}" + "".join(f"{f'x={xt:.7e}':<20s}" for xt in target_xs)
            f.write(header_j + "\n")
            j_cols = [_interp_1d_rows(x_edge, J_edge_g, xt) for xt in target_xs]
            for g in range(n_groups):
                row = f"{g + 1:<8d}" + "".join(f"{col[g]:<20.7e}" for col in j_cols)
                f.write(row + "\n")
    return
