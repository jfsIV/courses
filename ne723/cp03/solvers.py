import numpy as np
from scipy.linalg import solve_banded


def _normalize_flux_state(phi_g_avg, dx, domain_width, *arrays_to_scale):
    norm_factor = (1.0 / domain_width) * float(np.sum(phi_g_avg.T @ dx))
    if norm_factor == 0.0:
        raise ValueError("Cannot normalize fundamental mode when flux integral is zero.")
    scale = 1.0 / norm_factor

    phi_g_norm = phi_g_avg * scale
    scaled = [arr * scale if arr is not None else None for arr in arrays_to_scale]
    return (phi_g_norm, scale, *scaled)


def ml_mg_qd_solver(problem, mesh_dict, quad_dict, log_file):
    n_cells = mesh_dict["n_cells"]
    n_groups = mesh_dict["n_groups"]
    dx = mesh_dict["cell_widths"]
    domain_width = float(mesh_dict["cell_edges"][-1] - mesh_dict["cell_edges"][0])

    mu = quad_dict["mu"]
    n_angles = len(mu)

    # outer tolerances
    eps_k = problem.outer_tol_k
    eps_phi_rel = problem.outer_tol_phi_rel
    eps_phi_abs = problem.outer_tol_phi_abs

    # inner tolerances
    inner_eps_k = problem.inner_tol_k
    inner_eps_phi_rel = problem.inner_tol_phi_rel
    inner_eps_phi_abs = problem.inner_tol_phi_abs

    # initial guesses (s = 0), normalized to fundamental-mode convention
    s = 0
    k_prev = 1.0
    phi_g_avg = np.ones((n_cells, n_groups))
    phi_g_edge = np.ones((n_cells + 1, n_groups))
    J_g_edge = np.zeros((n_cells + 1, n_groups))

    phi_g_avg, _, phi_g_edge, J_g_edge = _normalize_flux_state(
        phi_g_avg, dx, domain_width, phi_g_edge, J_g_edge
    )
    phi_tot_prev = np.sum(phi_g_avg, axis=1)

    phi_lld = np.zeros((n_cells, n_groups, 2))
    phi_lld[:, :, 0] = phi_g_avg
    phi_lld[:, :, 1] = phi_g_avg

    psi_avg = np.zeros((n_angles, n_cells, n_groups))
    psi_edge = np.zeros((n_angles, n_cells + 1, n_groups))

    E_g_avg = np.full((n_cells, n_groups), 1.0 / 3.0)
    E_g_edge = np.full((n_cells + 1, n_groups), 1.0 / 3.0)
    C_L_g = np.full(n_groups, -0.5)
    C_R_g = np.full(n_groups, 0.5)

    outer_converged = False
    outer_iter_history = []
    inner_iter_counts = []
    k_history = []
    l_inf_history = []

    # outer iterations
    while not outer_converged:
        s += 1

        psi_avg, psi_edge = angular_mesh_sweep_mg(
            problem, mesh_dict, quad_dict, phi_lld, phi_g_avg, k_prev)

        E_g_avg, E_g_edge, C_L_g, C_R_g = compute_qd_boundary_factors(
            problem, quad_dict, psi_avg, psi_edge)

        phi_g_avg, phi_g_edge, J_g_edge = fv_loqd_solver(
            problem, mesh_dict, quad_dict, E_g_avg, E_g_edge, C_L_g, C_R_g,
            mode="multi-group", k_eff=k_prev, phi_g_prev=phi_g_avg)

        one_group_dict = compute_one_group_quantities(
            problem, mesh_dict, phi_g_avg, phi_g_edge, J_g_edge,
            E_g_avg, E_g_edge, C_L_g, C_R_g)

        # inner iterations
        ell = 0
        inner_converged = False
        k_inner = k_prev
        phi_tot_inner = np.sum(phi_g_avg, axis=1)
        phi_tot_edge_inner = np.sum(phi_g_edge, axis=1)
        J_tot_inner = np.sum(J_g_edge, axis=1)

        while not inner_converged:
            ell += 1
            k_inner_prev = k_inner
            phi_tot_inner_prev = phi_tot_inner.copy()

            phi_tot_inner, phi_tot_edge, J_tot_inner, k_inner = fv_loqd_solver(
                problem, mesh_dict, quad_dict,
                one_group_dict["E_avg"], one_group_dict["E_edge"],
                one_group_dict["C_L"], one_group_dict["C_R"],
                mode="one-group", one_group_xs=one_group_dict,
                k_eff=k_inner_prev, phi_tot_prev=phi_tot_inner_prev)

            dphi_inner = np.max(np.abs(phi_tot_inner - phi_tot_inner_prev))
            tol_phi_inner = inner_eps_phi_rel * np.max(np.abs(phi_tot_inner)) + inner_eps_phi_abs
            dk_inner = np.abs(k_inner - k_inner_prev)
            tol_k_inner = inner_eps_k * np.abs(k_inner)

            if dphi_inner <= tol_phi_inner and dk_inner <= tol_k_inner:
                inner_converged = True

        M_s = ell
        inner_iter_counts.append(M_s)

        k_curr = float(k_inner)

        # normalize group and total flux/current state each outer iteration
        (
            phi_g_avg,
            _,
            phi_g_edge,
            J_g_edge,
            phi_tot_curr,
            phi_tot_edge_curr,
            J_tot_curr,
        ) = _normalize_flux_state(
            phi_g_avg,
            dx,
            domain_width,
            phi_g_edge,
            J_g_edge,
            phi_tot_inner.copy(),
            phi_tot_edge_inner.copy(),
            J_tot_inner.copy(),
        )

        # prolongation to LLD
        phi_lld[:, :, 0] = 0.5 * phi_g_edge[:-1, :] + phi_g_avg - 0.5 * phi_g_edge[1:, :]
        phi_lld[:, :, 1] = -0.5 * phi_g_edge[:-1, :] + phi_g_avg + 0.5 * phi_g_edge[1:, :]

        # outer convergence check
        dphi_outer = np.max(np.abs(phi_tot_curr - phi_tot_prev))
        tol_phi_outer = eps_phi_rel * np.max(np.abs(phi_tot_curr)) + eps_phi_abs
        dk_outer = np.abs(k_curr - k_prev)
        tol_k_outer = eps_k * np.abs(k_curr)

        l_inf_history.append(dphi_outer)
        k_history.append(k_curr)
        outer_iter_history.append(s)

        msg = (
            f"Outer {s:3d} | Inner M_s = {M_s:3d} | k = {k_curr:.8f} | "
            f"dPhi_inf = {dphi_outer:.7e} | dk = {dk_outer:.7e}\n"
        )
        print(msg)
        log_file.write(msg)

        if dphi_outer <= tol_phi_outer and dk_outer <= tol_k_outer:
            outer_converged = True

        k_prev = k_curr
        phi_tot_prev = phi_tot_curr.copy()
        J_tot_prev = J_tot_curr.copy()

    # sweep and update QD/boundary factors using converged flux and k
    psi_avg, psi_edge = angular_mesh_sweep_mg(
        problem, mesh_dict, quad_dict, phi_lld, phi_g_avg, k_prev)
    E_g_avg, E_g_edge, C_L_g, C_R_g = compute_qd_boundary_factors(
        problem, quad_dict, psi_avg, psi_edge)

    results_dict = {
        "cell_centers": mesh_dict["cell_centers"],
        "cell_edges": mesh_dict["cell_edges"],
        "cell_widths": mesh_dict["cell_widths"],
        "mu": quad_dict["mu"],
        "k": k_prev,
        "psi_avg": psi_avg,
        "psi_edge": psi_edge,
        "phi_avg": phi_g_avg,
        "phi_edge": phi_g_edge,
        "J_edge": J_g_edge,
        "phi_tot_avg": phi_tot_prev,
        "J_tot_edge": J_tot_curr,
        "E_avg": E_g_avg,
        "E_edge": E_g_edge,
        "C_L": C_L_g,
        "C_R": C_R_g,
        "outer_iterations": np.array(outer_iter_history),
        "inner_iterations": np.array(inner_iter_counts),
        "k_history": np.array(k_history),
        "l_inf_history": np.array(l_inf_history),
        "n_iterations": s,
    }

    return results_dict


def angular_mesh_sweep_mg(problem, mesh_dict, quad_dict, phi_lld, phi_g_avg, k_eff):
    n_cells = mesh_dict["n_cells"]
    n_groups = mesh_dict["n_groups"]
    cell_widths = mesh_dict["cell_widths"]
    sigma_t = mesh_dict["sigma_t"]  # (n_cells, n_groups)
    sigma_s = mesh_dict["sigma_s"]  # (n_cells, g_from, g_to)
    sigma_f = mesh_dict["sigma_f"]  # (n_cells, n_groups)
    nu_f = mesh_dict["nu_f"]        # (n_cells, n_groups)
    chi = mesh_dict["chi"]          # (n_cells, n_groups)

    mu_arr = quad_dict["mu"]
    n_angles = len(mu_arr)

    psi_avg = np.zeros((n_angles, n_cells, n_groups))
    psi_edge = np.zeros((n_angles, n_cells + 1, n_groups))

    fission_rate_cell = np.sum(nu_f * sigma_f * phi_g_avg, axis=1) / k_eff

    for g in range(n_groups):
        in_scatter_cell = np.sum(sigma_s[:, :, g] * phi_g_avg, axis=1)
        q_g_cell = in_scatter_cell + chi[:, g] * fission_rate_cell

        phi_L = phi_lld[:, g, 0]
        phi_R = phi_lld[:, g, 1]

        psi_left_refl = np.zeros(n_angles)
        psi_right_refl = np.zeros(n_angles)

        max_refl_iters = 50
        refl_tol = 1e-12

        for _ in range(max_refl_iters):
            psi_left_prev = psi_left_refl.copy()
            psi_right_prev = psi_right_refl.copy()

            for m_idx, mu in enumerate(mu_arr):
                mirrored_idx = n_angles - m_idx - 1

                if mu > 0:
                    psi_incoming = 0.0
                    if problem.left_bc == "vacuum":
                        psi_incoming = 0.0
                    if problem.left_bc == "reflective":
                        psi_incoming = psi_left_refl[m_idx]

                    psi_edge[m_idx, 0, g] = psi_incoming

                    for cell_idx in range(n_cells):
                        dx_i = cell_widths[cell_idx]
                        st_ig = sigma_t[cell_idx, g]

                        a11 = 0.5 * (mu + st_ig * dx_i)
                        a12 = 0.5 * mu
                        a21 = -0.5 * mu
                        a22 = 0.5 * (mu + st_ig * dx_i)

                        f1 = 0.25 * dx_i * (sigma_s[cell_idx, g, g] * phi_L[cell_idx] + q_g_cell[cell_idx]) + mu * psi_incoming
                        f2 = 0.25 * dx_i * (sigma_s[cell_idx, g, g] * phi_R[cell_idx] + q_g_cell[cell_idx])

                        det = a11 * a22 - a12 * a21
                        psi_L = (f1 * a22 - f2 * a12) / det
                        psi_R = (f2 * a11 - f1 * a21) / det

                        psi_avg[m_idx, cell_idx, g] = 0.5 * (psi_L + psi_R)
                        psi_edge[m_idx, cell_idx + 1, g] = psi_R
                        psi_incoming = psi_R

                    if problem.right_bc == "reflective":
                        psi_right_refl[mirrored_idx] = psi_edge[m_idx, n_cells, g]

                if mu < 0:
                    psi_incoming = 0.0
                    if problem.right_bc == "vacuum":
                        psi_incoming = 0.0
                    if problem.right_bc == "reflective":
                        psi_incoming = psi_right_refl[m_idx]

                    psi_edge[m_idx, n_cells, g] = psi_incoming

                    for cell_idx in range(n_cells - 1, -1, -1):
                        dx_i = cell_widths[cell_idx]
                        st_ig = sigma_t[cell_idx, g]

                        a11 = 0.5 * (-mu + st_ig * dx_i)
                        a12 = 0.5 * mu
                        a21 = -0.5 * mu
                        a22 = 0.5 * (-mu + st_ig * dx_i)

                        f1 = 0.25 * dx_i * (sigma_s[cell_idx, g, g] * phi_L[cell_idx] + q_g_cell[cell_idx])
                        f2 = 0.25 * dx_i * (sigma_s[cell_idx, g, g] * phi_R[cell_idx] + q_g_cell[cell_idx]) - mu * psi_incoming

                        det = a11 * a22 - a12 * a21
                        psi_L = (f1 * a22 - f2 * a12) / det
                        psi_R = (f2 * a11 - f1 * a21) / det

                        psi_avg[m_idx, cell_idx, g] = 0.5 * (psi_L + psi_R)
                        psi_edge[m_idx, cell_idx, g] = psi_L
                        psi_incoming = psi_L

                    if problem.left_bc == "reflective":
                        psi_left_refl[mirrored_idx] = psi_edge[m_idx, 0, g]

            needs_left = problem.left_bc == "reflective"
            needs_right = problem.right_bc == "reflective"

            if not needs_left and not needs_right:
                break

            diff_left = np.max(np.abs(psi_left_refl - psi_left_prev)) if needs_left else 0.0
            diff_right = np.max(np.abs(psi_right_refl - psi_right_prev)) if needs_right else 0.0
            if max(diff_left, diff_right) <= refl_tol:
                break

    return psi_avg, psi_edge


def compute_qd_boundary_factors(problem, quad_dict, psi_avg, psi_edge):
    mu = quad_dict["mu"]
    w = quad_dict["w"]

    pos_mask = mu > 0
    neg_mask = mu < 0

    w_grid = w[:, None, None]
    mu2_grid = (mu[:, None, None]) ** 2

    num_avg = np.sum(mu2_grid * psi_avg * w_grid, axis=0)
    den_avg = np.sum(psi_avg * w_grid, axis=0)
    E_avg = np.divide(num_avg, den_avg, out=np.full_like(num_avg, 1.0 / 3.0), where=den_avg != 0.0)

    num_edge = np.sum(mu2_grid * psi_edge * w_grid, axis=0)
    den_edge = np.sum(psi_edge * w_grid, axis=0)
    E_edge = np.divide(num_edge, den_edge, out=np.full_like(num_edge, 1.0 / 3.0), where=den_edge != 0.0)

    num_L = np.sum(mu[neg_mask, None] * psi_edge[neg_mask, 0, :] * w[neg_mask, None], axis=0)
    den_L = np.sum(psi_edge[neg_mask, 0, :] * w[neg_mask, None], axis=0)
    C_L_g = np.divide(num_L, den_L, out=np.full_like(num_L, -0.5), where=den_L != 0.0)

    num_R = np.sum(mu[pos_mask, None] * psi_edge[pos_mask, -1, :] * w[pos_mask, None], axis=0)
    den_R = np.sum(psi_edge[pos_mask, -1, :] * w[pos_mask, None], axis=0)
    C_R_g = np.divide(num_R, den_R, out=np.full_like(num_R, 0.5), where=den_R != 0.0)

    return E_avg, E_edge, C_L_g, C_R_g


def compute_one_group_quantities(
    problem, mesh_dict, phi_g_avg, phi_g_edge, J_g_edge,
    E_g_avg, E_g_edge, C_L_g, C_R_g,
):
    sigma_a = mesh_dict["sigma_a"]  # (n_cells, n_groups)
    sigma_f = mesh_dict["sigma_f"]  # (n_cells, n_groups)
    nu_f = mesh_dict["nu_f"]        # (n_cells, n_groups)

    phi_tot_avg = np.sum(phi_g_avg, axis=1)
    phi_tot_edge = np.sum(phi_g_edge, axis=1)
    J_tot_edge = np.sum(J_g_edge, axis=1)

    tot_fission_prod = np.sum(nu_f * sigma_f * phi_g_avg, axis=1)

    sigma_a_1g = np.divide(
        np.sum(sigma_a * phi_g_avg, axis=1),
        phi_tot_avg,
        out=np.zeros_like(phi_tot_avg),
        where=phi_tot_avg != 0.0,
    )
    nu_sigma_f_1g = np.divide(
        tot_fission_prod,
        phi_tot_avg,
        out=np.zeros_like(phi_tot_avg),
        where=phi_tot_avg != 0.0,
    )

    E_avg_1g = np.divide(
        np.sum(E_g_avg * phi_g_avg, axis=1),
        phi_tot_avg,
        out=np.full_like(phi_tot_avg, 1.0 / 3.0),
        where=phi_tot_avg != 0.0,
    )
    E_edge_1g = np.divide(
        np.sum(E_g_edge * phi_g_edge, axis=1),
        phi_tot_edge,
        out=np.full_like(phi_tot_edge, 1.0 / 3.0),
        where=phi_tot_edge != 0.0,
    )

    phi_L_tot = np.sum(phi_g_edge[0, :])
    phi_R_tot = np.sum(phi_g_edge[-1, :])
    C_L_1g = float(np.sum(C_L_g * phi_g_edge[0, :]) / phi_L_tot) if phi_L_tot != 0.0 else 0.0
    C_R_1g = float(np.sum(C_R_g * phi_g_edge[-1, :]) / phi_R_tot) if phi_R_tot != 0.0 else 0.0

    one_group_quantities = {
        "phi_tot_avg": phi_tot_avg,
        "phi_tot_edge": phi_tot_edge,
        "J_tot_edge": J_tot_edge,
        "sigma_a": sigma_a_1g,
        "nu_sigma_f": nu_sigma_f_1g,
        "E_avg": E_avg_1g,
        "E_edge": E_edge_1g,
        "C_L": C_L_1g,
        "C_R": C_R_1g,
    }

    return one_group_quantities


def fv_loqd_solver(
    problem, mesh_dict, quad_dict, E_avg, E_edge, C_L, C_R, mode="multi-group",
    one_group_xs=None, k_eff=1.0, phi_g_prev=None, phi_tot_prev=None,
):
    n_cells = mesh_dict["n_cells"]
    n_groups = mesh_dict["n_groups"]
    dx = mesh_dict["cell_widths"]
    sigma_t = mesh_dict["sigma_t"]
    sigma_a = mesh_dict["sigma_a"]
    sigma_s = mesh_dict["sigma_s"]
    sigma_f = mesh_dict["sigma_f"]
    nu_f = mesh_dict["nu_f"]
    chi = mesh_dict["chi"]

    if mode == "multi-group":
        phi_avg_out = np.zeros((n_cells, n_groups))
        phi_edge_out = np.zeros((n_cells + 1, n_groups))
        J_edge_out = np.zeros((n_cells + 1, n_groups))

        phi_g_work = phi_g_prev.copy()

        for g in range(n_groups):
            fission_rate_cell = np.sum(nu_f * sigma_f * phi_g_work, axis=1) / k_eff
            in_scatter = np.sum(sigma_s[:, :, g] * phi_g_work, axis=1) - sigma_s[:, g, g] * phi_g_work[:, g]
            removal_g = sigma_a[:, g] + (np.sum(sigma_s[:, g, :], axis=1) - sigma_s[:, g, g])
            q_g = in_scatter + chi[:, g] * fission_rate_cell

            a_banded = np.zeros((3, n_cells))
            f = q_g * dx

            tau = sigma_t[:, g] * dx
            denom_adj = tau[:-1] + tau[1:]

            a_banded[0, 1:] = -2.0 * E_avg[1:, g] / denom_adj
            a_banded[2, :-1] = -2.0 * E_avg[:-1, g] / denom_adj

            a_banded[1, 1:-1] = (
                2.0 * E_avg[1:-1, g] / denom_adj[:-1]
                + removal_g[1:-1] * dx[1:-1]
                + 2.0 * E_avg[1:-1, g] / denom_adj[1:]
            )

            # left BC
            denom_L = E_edge[0, g] - 0.5 * tau[0] * C_L[g]
            a_banded[1, 0] = 2.0 * E_avg[0, g] / denom_adj[0] + (C_L[g] * E_avg[0, g] / denom_L) + removal_g[0] * dx[0]
            f[0] = q_g[0] * dx[0]
            if problem.left_bc == "reflective":
                denom_L = E_edge[0, g]
                a_banded[1, 0] = 2.0 * E_avg[0, g] / denom_adj[0] + removal_g[0] * dx[0]
                f[0] = q_g[0] * dx[0]

            # right BC
            denom_R = E_edge[-1, g] + 0.5 * tau[-1] * C_R[g]
            a_banded[1, -1] = 2.0 * E_avg[-1, g] / denom_adj[-1] + (C_R[g] * E_avg[-1, g] / denom_R) + removal_g[-1] * dx[-1]
            f[-1] = q_g[-1] * dx[-1]
            if problem.right_bc == "reflective":
                denom_R = E_edge[-1, g]
                a_banded[1, -1] = 2.0 * E_avg[-1, g] / denom_adj[-1] + removal_g[-1] * dx[-1]
                f[-1] = q_g[-1] * dx[-1]

            phi_g = solve_banded((1, 1), a_banded, f)
            phi_avg_out[:, g] = phi_g
            phi_g_work[:, g] = phi_g

            # edge fluxes and currents
            phi_edge_out[1:-1, g] = (
                tau[1:] * E_avg[:-1, g] * phi_g[:-1] + tau[:-1] * E_avg[1:, g] * phi_g[1:]
            ) / (E_edge[1:-1, g] * denom_adj)
            J_edge_out[1:-1, g] = (2.0 / denom_adj) * (E_avg[:-1, g] * phi_g[:-1] - E_avg[1:, g] * phi_g[1:])

            phi_edge_out[0, g] = (E_avg[0, g] * phi_g[0]) / denom_L
            J_edge_out[0, g] = (C_L[g] * E_avg[0, g] * phi_g[0]) / denom_L
            if problem.left_bc == "reflective":
                phi_edge_out[0, g] = E_avg[0, g] * phi_g[0] / denom_L
                J_edge_out[0, g] = 0.0

            phi_edge_out[-1, g] = (E_avg[-1, g] * phi_g[-1]) / denom_R
            J_edge_out[-1, g] = (C_R[g] * E_avg[-1, g] * phi_g[-1]) / denom_R
            if problem.right_bc == "reflective":
                phi_edge_out[-1, g] = E_avg[-1, g] * phi_g[-1] / denom_R
                J_edge_out[-1, g] = 0.0

        return phi_avg_out, phi_edge_out, J_edge_out

    if mode == "one-group":
        sigma_a_1g = one_group_xs["sigma_a"]
        nu_sigma_f_1g = one_group_xs["nu_sigma_f"]
        sigma_t_1g = one_group_xs.get("sigma_t", np.mean(sigma_t, axis=1))

        delta = 1e-3
        sigma_tilde = (1.0 - delta) * np.minimum(sigma_a_1g, (1.0 / k_eff) * nu_sigma_f_1g)

        sigma_a_shifted = sigma_a_1g - sigma_tilde
        rhs_fission_density = ((nu_sigma_f_1g / k_eff) - sigma_tilde) * phi_tot_prev

        tau_1g = sigma_t_1g * dx
        denom_adj = tau_1g[:-1] + tau_1g[1:]

        a_banded = np.zeros((3, n_cells))
        f = rhs_fission_density * dx

        a_banded[0, 1:] = -2.0 * E_avg[1:] / denom_adj
        a_banded[2, :-1] = -2.0 * E_avg[:-1] / denom_adj
        a_banded[1, 1:-1] = (
            2.0 * E_avg[1:-1] / denom_adj[:-1]
            + sigma_a_shifted[1:-1] * dx[1:-1]
            + 2.0 * E_avg[1:-1] / denom_adj[1:]
        )

        denom_L = E_edge[0] - 0.5 * tau_1g[0] * C_L
        denom_R = E_edge[-1] + 0.5 * tau_1g[-1] * C_R
        a_banded[1, 0] = 2.0 * E_avg[0] / denom_adj[0] + sigma_a_shifted[0] * dx[0] + (C_L * E_avg[0] / denom_L)
        a_banded[1, -1] = 2.0 * E_avg[-1] / denom_adj[-1] + sigma_a_shifted[-1] * dx[-1] + (C_R * E_avg[-1] / denom_R)

        if problem.left_bc == "reflective":
            denom_L = E_edge[0]
            a_banded[1, 0] = 2.0 * E_avg[0] / denom_adj[0] + sigma_a_shifted[0] * dx[0]

        if problem.right_bc == "reflective":
            denom_R = E_edge[-1]
            a_banded[1, -1] = 2.0 * E_avg[-1] / denom_adj[-1] + sigma_a_shifted[-1] * dx[-1]

        phi_tot = solve_banded((1, 1), a_banded, f)

        phi_edge = np.zeros(n_cells + 1)
        J_edge = np.zeros(n_cells + 1)

        phi_edge[1:-1] = (
            tau_1g[1:] * E_avg[:-1] * phi_tot[:-1] + tau_1g[:-1] * E_avg[1:] * phi_tot[1:]
        ) / (E_edge[1:-1] * denom_adj)
        J_edge[1:-1] = (2.0 / denom_adj) * (E_avg[:-1] * phi_tot[:-1] - E_avg[1:] * phi_tot[1:])

        phi_edge[0] = E_avg[0] * phi_tot[0] / denom_L
        phi_edge[-1] = E_avg[-1] * phi_tot[-1] / denom_R
        J_edge[0] = C_L * E_avg[0] * phi_tot[0] / denom_L
        J_edge[-1] = C_R * E_avg[-1] * phi_tot[-1] / denom_R

        if problem.left_bc == "reflective":
            J_edge[0] = 0.0

        if problem.right_bc == "reflective":
            J_edge[-1] = 0.0

        fission_prod_tot = np.sum(nu_sigma_f_1g * dx * phi_tot)
        absorption_tot = np.sum(sigma_a_1g * dx * phi_tot)
        net_leakage = J_edge[-1] - J_edge[0]
        denom_k = net_leakage + absorption_tot
        k_new = fission_prod_tot / denom_k if denom_k != 0.0 else k_eff

        return phi_tot, phi_edge, J_edge, k_new
