import numpy as np
import scipy.linalg
import matplotlib.pyplot as plt

# data
t = np.array([
    0.0100, 0.0400, 0.1400, 0.2100, 0.2200,
    0.3800, 0.4600, 0.4800, 0.6000, 0.6600,
    0.7200, 0.7900, 0.9200, 0.9700, 0.9900
])

f = np.array([
    0.0639, -0.0973, 0.5178, 0.9686, 0.7827,
    0.9832, 0.8183, 0.6544, 0.3314, 0.0661,
    -0.1612, -0.5417, -1.0467, -1.0230, -1.0262
])


# functions
def direct_solve(n):
    A = np.vander(t, N=n + 1, increasing=True)
    return np.linalg.solve(A.T @ A, A.T @ f)


def qr_decomp(n):
    A = np.vander(t, N=n + 1, increasing=True)
    Q, R = np.linalg.qr(A, mode='reduced')
    return scipy.linalg.solve_triangular(R, Q.T @ f)


def n_solver(solver, max_n):
    return [solver(order) for order in range(1, max_n + 1)]


def calc_rel_err(soln_list):
    rel_errors = []
    f_norm = np.linalg.norm(f)
    for x in soln_list:
        A = np.vander(t, N=len(x), increasing=True)
        phi = A @ x
        rel_errors.append(np.linalg.norm(phi - f) / f_norm)
    return rel_errors


def calculate_error(max_n):
    f_norm = np.linalg.norm(f)
    for solver in [direct_solve, qr_decomp]:
        print(f"=== {solver.__name__} ===")
        for n in range(1, max_n + 1):
            A = np.vander(t, N=n + 1, increasing=True)
            x = solver(n)
            rel_err = np.linalg.norm(A @ x - f) / f_norm
            cond_num = np.linalg.cond(A.T @ A, 2)
            print(f"n = {n:2d} | Rel Error: {rel_err:.6e} | cond(A^T A): {cond_num:.6e}")
        print()


def plot_solver(solver, n, label):
    if solver == direct_solve:
        save_path = f"direct_n{n}.png"
    if solver == qr_decomp:
        save_path = f"qr_n{n}.png"

    ts = np.linspace(0, 1, 300)
    x = solver(n)
    phis = np.vander(ts, N=n+1, increasing=True) @ x

    plt.figure(figsize=(6, 4))
    plt.scatter(t, f, color='black', label='Data')
    plt.plot(ts, phis, label=f'{label} (n = {n})')
    plt.xlabel('t')
    plt.ylabel('f(t)')
    plt.legend()
    plt.savefig(save_path, dpi=600)
    plt.close()




# results
calculate_error(14)

[plot_solver(qr_decomp, n, "QR") for n in [2, 3, 4, 5, 14]]
plot_solver(direct_solve, 14, "Normal Eq")
