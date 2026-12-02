from pathlib import Path
import matplotlib.pyplot as plt
import numpy as np


def generate_report_plots(data, results_dir):
    results_dir = Path(results_dir)
    plots_dir = results_dir / "plots"
    plots_dir.mkdir(parents=True, exist_ok=True)

    plot_k_history(data, plots_dir)
    plot_convergence_history(data, plots_dir)
    plot_cell_avg_group_flux(data, plots_dir)
    plot_cell_avg_total_flux(data, plots_dir)
    plot_flux_norm_log_metric(data, plots_dir)
    plot_cell_edge_group_current(data, plots_dir)
    plot_cell_edge_total_current(data, plots_dir)
    plot_cell_edge_group_flux(data, plots_dir)
    plot_spectrum_at_x054(data, plots_dir)


def plot_k_history(data, plots_dir):
    k_hist = np.asarray(data["k_history"], dtype=float)
    iters = np.arange(1, len(k_hist) + 1)

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.plot(iters, k_hist, linewidth=1.6)
    ax.set_xlabel(r"Outer Iteration Index $s$")
    ax.set_ylabel(r"$k^{(s)}$")
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "01_k_history.png", dpi=600)
    plt.close(fig)


def plot_convergence_history(data, plots_dir):
    l_inf_hist = np.asarray(data["l_inf_history"], dtype=float)
    iters = np.arange(1, len(l_inf_hist) + 1)

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.semilogy(iters, l_inf_hist, linewidth=1.6)
    ax.set_xlabel(r"Outer Iteration Index $s$")
    ax.set_ylabel(r"$\|\phi^{(s)} - \phi^{(s-1)}\|_\infty$")
    ax.grid(True, which="both", linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "02_convergence_history.png", dpi=600)
    plt.close(fig)


def plot_cell_avg_group_flux(data, plots_dir):
    x_i = np.asarray(data["cell_centers"], dtype=float)
    phi_g = np.asarray(data["phi_avg"], dtype=float)
    n_groups = phi_g.shape[1]

    fig, ax = plt.subplots(figsize=(7, 4.5))
    for g in range(n_groups):
        ax.plot(x_i, phi_g[:, g], linewidth=1.6, label=rf"$g={g + 1}$")
    ax.set_xlabel(r"$x_i$ (cm)")
    ax.set_ylabel(r"$\phi_{g,i}$")
    ax.legend(ncol=2 if n_groups > 4 else 1)
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "03_phi_avg_groups.png", dpi=600)
    plt.close(fig)


def plot_cell_avg_total_flux(data, plots_dir):
    x_i = np.asarray(data["cell_centers"], dtype=float)
    phi_tot = np.asarray(data["phi_tot_avg"], dtype=float)

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.plot(x_i, phi_tot, linewidth=1.6)
    ax.set_xlabel(r"$x_i$ (cm)")
    ax.set_ylabel(r"$\phi_i$")
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "04_phi_tot_avg.png", dpi=600)
    plt.close(fig)


def plot_flux_norm_log_metric(data, plots_dir):
    x_i = np.asarray(data["cell_centers"], dtype=float)
    phi_g = np.asarray(data["phi_avg"], dtype=float)

    sum_sq = np.sum(phi_g ** 2, axis=1)
    arg = np.maximum(1.0 - sum_sq, np.finfo(float).tiny)
    metric = np.log10(arg)

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.plot(x_i, metric, linewidth=1.6)
    ax.set_xlabel(r"$x_i$ (cm)")
    ax.set_ylabel(r"$\log_{10}\left(1 - \sum_{g=1}^{G} \phi_{g,i}^2\right)$")
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "05_log_one_minus_sum_phi_sq.png", dpi=600)
    plt.close(fig)


def plot_cell_edge_group_current(data, plots_dir):
    x_edge = np.asarray(data["cell_edges"], dtype=float)
    J_g = np.asarray(data["J_edge"], dtype=float)
    n_groups = J_g.shape[1]

    fig, ax = plt.subplots(figsize=(7, 4.5))
    for g in range(n_groups):
        ax.plot(x_edge, J_g[:, g], linewidth=1.6, label=rf"$g={g + 1}$")
    ax.set_xlabel(r"$x_{i+1/2}$ (cm)")
    ax.set_ylabel(r"$J_{g,i+1/2}$")
    ax.legend(ncol=2 if n_groups > 4 else 1)
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "06_J_edge_groups.png", dpi=600)
    plt.close(fig)


def plot_cell_edge_total_current(data, plots_dir):
    x_edge = np.asarray(data["cell_edges"], dtype=float)
    J_tot = np.asarray(data["J_tot_edge"], dtype=float)

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.plot(x_edge, J_tot, linewidth=1.6)
    ax.set_xlabel(r"$x_{i+1/2}$ (cm)")
    ax.set_ylabel(r"$J_{i+1/2}$")
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "07_J_tot_edge.png", dpi=600)
    plt.close(fig)


def plot_cell_edge_group_flux(data, plots_dir):
    x_edge = np.asarray(data["cell_edges"], dtype=float)
    phi_edge = np.asarray(data["phi_edge"], dtype=float)
    n_groups = phi_edge.shape[1]

    fig, ax = plt.subplots(figsize=(7, 4.5))
    for g in range(n_groups):
        ax.plot(x_edge, phi_edge[:, g], linewidth=1.6, label=rf"$g={g + 1}$")
    ax.set_xlabel(r"$x_{i+1/2}$ (cm)")
    ax.set_ylabel(r"$\phi_{g,i+1/2}$")
    ax.legend(ncol=2 if n_groups > 4 else 1)
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "08_phi_edge_groups.png", dpi=600)
    plt.close(fig)


def plot_spectrum_at_x054(data, plots_dir):
    x_edge = np.asarray(data["cell_edges"], dtype=float)
    phi_edge = np.asarray(data["phi_edge"], dtype=float)
    n_groups = phi_edge.shape[1]
    groups = np.arange(1, n_groups + 1)

    spec_054 = np.array([
        np.interp(0.54, x_edge, phi_edge[:, g]) for g in range(n_groups)
    ])

    fig, ax = plt.subplots(figsize=(7, 4.5))
    ax.plot(groups, spec_054, linewidth=1.6)
    ax.set_xlabel(r"Energy Group $g$")
    ax.set_ylabel(r"$\phi_g(x = 0.54\text{ cm})$")
    ax.set_xticks(groups)
    ax.grid(True, linestyle="--", alpha=0.6)
    fig.tight_layout()
    fig.savefig(plots_dir / "09_spectrum_x_0p54.png", dpi=600)
    plt.close(fig)
