import matplotlib.pyplot as plt
import numpy as np
from pathlib import Path
import scipy.sparse as sp
from scipy.sparse.linalg import splu, cg, LinearOperator


# start AI code ################################################################
def heat_forward_solve_2d(v, model_data):
    """
    Solves the 2D heat equation using second-order centered finite differences
    in space and implicit Euler in time with homogeneous Dirichlet BCs.
    """
    nx = model_data["nx"]
    nt = model_data["nt"]
    lu = model_data["lu"]

    u = np.asarray(v, dtype=float).ravel()
    for _ in range(nt):
        u = lu.solve(u)

    return u


def setup_problem(nx=2**5, seed=0):
    rng = np.random.default_rng(seed)

    # True initial state
    def u0_func(x, y):
        return (
            ((x - 0.125) ** 2 + (y - 0.125) ** 2 <= 0.01) * 10.0
            + ((x - 0.5) ** 2 + (y - 0.5) ** 2 <= 0.01) * 5.0
        )

    kappa = 0.0025  # diffusion coefficient

    # Spatial discretization
    h = 1.0 / nx
    xi = np.linspace(0.0, 1.0, nx + 1)
    Xi, Yi = np.meshgrid(xi, xi)

    m = nx - 1
    I_m = sp.eye(m, format="csc")
    e = np.ones(m)
    T = sp.diags([-e, 4.0 * e, -e], [-1, 0, 1], shape=(m, m), format="csc")
    S = sp.diags([-e, -e], [-1, 1], shape=(m, m), format="csc")
    K = sp.kron(I_m, T, format="csc") + sp.kron(S, I_m, format="csc")
    A = kappa * (1.0 / h**2) * K

    # Time discretization
    t0 = 0.0
    tf = 8.0
    nt = 300 + 1
    dt = tf / (nt - 1)

    # Pre-factorize (I + dt * A) once for fast implicit Euler steps
    N = (nx - 1) ** 2
    I_N = sp.eye(N, format="csc")
    L = (I_N + dt * A).tocsc()
    lu = splu(L)

    model_data = {
        "A": A,
        "h": h,
        "nx": nx,
        "m": m,
        "tf": tf,
        "nt": nt,
        "dt": dt,
        "R": (1.0 / h**2) * K,
        "lu": lu,
    }

    # Synthesize observational data
    ut_grid = u0_func(Xi, Yi)[1:-1, 1:-1]
    ut = ut_grid.ravel(order="F")

    ud0 = heat_forward_solve_2d(ut, model_data)
    s = np.linalg.norm(ud0, ord=np.inf) * 0.05
    ud = ud0 + s * rng.standard_normal(N)

    # Forward operator F(v)
    F = lambda v: heat_forward_solve_2d(v, model_data)

    return ut, ud, F, model_data, Xi, Yi
# end AI code ##################################################################


def solve_inverse_heat(nx, alpha, tolerence=1e-6, max_iterations=1_000, seed=0):
    # initialize problem
    ut, ud, F, model_data, Xi, Yi = setup_problem(nx=nx, seed=seed)
    R = model_data["R"]
    N = (nx - 1)**2

    # define normal equation. note: F^T=F, F^T * F * v = F(F(v))
    def H_vec(v):
        return F(F(v)) + alpha * (R @ v)

    # wrap H_vec into a matrix-free operator
    H_operator = LinearOperator(shape=(N, N), matvec=H_vec, dtype=float)

    # compute rhs vector
    rhs = F(ud)
    rhs_norm = np.linalg.norm(rhs)

    # solve normal equations via CG
    res_history = [1.0]
    def callback(xk): res_history.append(np.linalg.norm(rhs - H_vec(xk)) / rhs_norm)

    m_rec, info = cg(
        H_operator, rhs, rtol=tolerence, atol=0.0,
        maxiter=max_iterations, callback=callback
    )

    k = len(res_history) - 1
    return m_rec, ut, k, np.array(res_history), info, Xi, Yi


# part c
def do_part_c():
    n_x = 2**7
    alphas = [10.0**exp for exp in range(-11, 1)]
    tolerence = 1e-6
    max_iterations = 1_000

    results_dir = Path("part_c")
    results_dir.mkdir(parents=True, exist_ok=True)

    results = {}
    for alpha in alphas:
        m_rec, ut, k, res_history, info, Xi, Yi = solve_inverse_heat(
            nx=n_x, alpha=alpha, tolerence=tolerence,
            max_iterations=max_iterations, seed=0,
        )
        rel_err = np.linalg.norm(m_rec - ut) / np.linalg.norm(ut)
        results[alpha] = {
            "m_rec": m_rec,
            "ut": ut,
            "k": k,
            "res_history": res_history,
            "rel_err": rel_err,
            "Xi": Xi,
            "Yi": Yi,
        }
        print(f"alpha = {alpha:.0e} | CG iters = {k:3d} | Rel L2 Error = {rel_err:.4f}")

    def to_grid(vec):
        grid = np.zeros((n_x + 1, n_x + 1))
        grid[1:-1, 1:-1] = vec.reshape((n_x - 1, n_x - 1), order="F")
        return grid

    Xi = results[alphas[0]]["Xi"]
    Yi = results[alphas[0]]["Yi"]

    for alpha in alphas:
        # reconstruction plot
        fig, ax = plt.subplots(figsize=(5.5, 4.5))
        m_grid = to_grid(results[alpha]["m_rec"])
        im = ax.pcolormesh(Xi, Yi, m_grid, shading="auto", cmap="viridis", vmin=0, vmax=10)
        ax.set_xlabel("$x_1$")
        ax.set_ylabel("$x_2$")
        ax.set_aspect("equal")
        fig.colorbar(im, ax=ax)
        plt.tight_layout()
        plt.savefig(results_dir / f"recon_alpha_{alpha:.0e}.png", dpi=200)
        plt.close(fig)

        # semilogy residual plot
        fig, ax = plt.subplots(figsize=(6.5, 4.5))
        res_history = results[alpha]["res_history"]
        ax.semilogy(range(len(res_history)), res_history)
        ax.set_xlabel("CG Iteration $k$")
        ax.set_ylabel(r"Relative Residual $\|\mathbf{b}_{\mathrm{rhs}} - \mathcal{H}\boldsymbol{m}_k\|_2 / \|\mathbf{b}_{\mathrm{rhs}}\|_2$")
        ax.grid(True, which="both", linestyle="--", alpha=0.6)
        plt.tight_layout()
        plt.savefig(results_dir / f"residuals_alpha_{alpha:.0e}.png", dpi=200)
        plt.close(fig)

    best_alpha = min(alphas, key=lambda a: results[a]["rel_err"])
    best = results[best_alpha]
    print(f"\nBest alpha: {best_alpha:.0e} | CG iterations: {best['k']} | Rel L2 Error: {best['rel_err']:.4f}")

    return results, best_alpha


# part d
def do_part_d(alpha):
    nx_list = [2**6, 2**7, 2**8]
    tolerence = 1e-6
    max_iterations = 1_000

    results_dir = Path("part_d")
    results_dir.mkdir(parents=True, exist_ok=True)

    results = {}
    for nx in nx_list:
        m_rec, ut, k, res_hist, info, Xi, Yi = solve_inverse_heat(
            nx=nx, alpha=alpha, tolerence=tolerence, 
            max_iterations=max_iterations, seed=0,
        )
        rel_err = np.linalg.norm(m_rec - ut) / np.linalg.norm(ut)
        results[nx] = {
            "m_rec": m_rec,
            "ut": ut,
            "k": k,
            "res_hist": res_hist,
            "rel_err": rel_err,
            "Xi": Xi,
            "Yi": Yi,
        }
        print(f"nx = 2^{int(np.log2(nx))} ({nx:3d}) | CG iters = {k:3d} | Rel L2 Error = {rel_err:.4f}")

        # reconstruction plot
        grid = np.zeros((nx + 1, nx + 1))
        grid[1:-1, 1:-1] = m_rec.reshape((nx - 1, nx - 1), order="F")

        fig, ax = plt.subplots(figsize=(5.5, 4.5))
        im = ax.pcolormesh(Xi, Yi, grid, shading="auto", cmap="viridis", vmin=0, vmax=10)
        ax.set_xlabel("$x_1$")
        ax.set_ylabel("$x_2$")
        ax.set_aspect("equal")
        fig.colorbar(im, ax=ax)
        plt.tight_layout()
        plt.savefig(results_dir / f"recon_nx_{nx}.png", dpi=200)
        plt.close(fig)

        # semilogy residual plot
        fig, ax = plt.subplots(figsize=(6.5, 4.5))
        ax.semilogy(range(len(res_hist)), res_hist)
        ax.set_xlabel("CG Iteration $k$")
        ax.set_ylabel(r"Relative Residual $\|\mathbf{b}_{\mathrm{rhs}} - \mathcal{H}\boldsymbol{m}_k\|_2 / \|\mathbf{b}_{\mathrm{rhs}}\|_2$")
        ax.grid(True, which="both", linestyle="--", alpha=0.6)
        plt.tight_layout()
        plt.savefig(results_dir / f"residuals_nx_{nx}.png", dpi=200)
        plt.close(fig)

    return results


# solutions
#do_part_c()
#do_part_d(alpha=1e-8)
