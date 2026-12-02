import numpy as np


def discretize_space(problem):
    region_edges = np.array(problem.region_boundaries, dtype=float)
    region_widths = region_edges[1:] - region_edges[:-1]
    delta_xs = np.array(problem.delta_xs, dtype=float)

    n_cells_per_region = np.round(region_widths / delta_xs).astype(int)
    n_cells_total = int(np.sum(n_cells_per_region))
    n_regions = len(region_widths)

    cell_edges = [region_edges[0]]
    for region_idx in range(n_regions):
        sub_edges = np.linspace(
            region_edges[region_idx],
            region_edges[region_idx + 1],
            n_cells_per_region[region_idx] + 1,
        )
        cell_edges.extend(sub_edges[1:])

    cell_edges = np.array(cell_edges)
    cell_widths = cell_edges[1:] - cell_edges[:-1]
    cell_centers = 0.5 * (cell_edges[1:] + cell_edges[:-1])

    region_materials = problem.region_materials
    mg_xs_dict = problem.mg_xs_dict

    first_mat_xs = next(iter(mg_xs_dict.values()))
    n_groups = len(first_mat_xs["sigma_t"])

    sigma_t = np.zeros((n_cells_total, n_groups))
    sigma_a = np.zeros((n_cells_total, n_groups))
    nu_f = np.zeros((n_cells_total, n_groups))
    sigma_f = np.zeros((n_cells_total, n_groups))
    chi = np.zeros((n_cells_total, n_groups))
    sigma_s = np.zeros((n_cells_total, n_groups, n_groups))
    material_per_cell = []

    start_idx = 0
    for reg_idx in range(n_regions):
        end_idx = start_idx + n_cells_per_region[reg_idx]
        mat_name = region_materials[reg_idx]
        xs = mg_xs_dict[mat_name]

        sigma_t[start_idx:end_idx, :] = xs["sigma_t"]
        sigma_a[start_idx:end_idx, :] = xs["sigma_a"]
        nu_f[start_idx:end_idx, :] = xs["nu_f"]
        sigma_f[start_idx:end_idx, :] = xs["sigma_f"]
        chi[start_idx:end_idx, :] = xs["chi"]
        sigma_s[start_idx:end_idx, :, :] = xs["sigma_s"]

        material_per_cell.extend([mat_name] * (end_idx - start_idx))
        start_idx = end_idx

    mesh_dict = {
        "n_cells": n_cells_total,
        "n_groups": n_groups,
        "cell_edges": cell_edges,
        "cell_widths": cell_widths,
        "cell_centers": cell_centers,
        "region_materials": region_materials,
        "materials": material_per_cell,
        "sigma_t": sigma_t,
        "sigma_a": sigma_a,
        "nu_f": nu_f,
        "sigma_f": sigma_f,
        "chi": chi,
        "sigma_s": sigma_s,
    }

    return mesh_dict
