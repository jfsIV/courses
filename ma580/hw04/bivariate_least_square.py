import numpy as np
import scipy.io as sio
import scipy.linalg
import matplotlib.pyplot as plt


# AI CODE START ################################################################
def load_dataset(filename):
    data = sio.loadmat(filename)
    if "x1" in data and "x2" in data:
        return data["x1"].ravel(), data["x2"].ravel(), data["f"].ravel()
    if "x_v" in data and "y_v" in data:
        return data["x_v"].ravel(), data["y_v"].ravel(), data["f_v"].ravel()
    raise KeyError(f"Unexpected keys in {filename}: {list(data.keys())}")


# Load all three datasets
x1_dense, x2_dense, f_dense = load_dataset("data/data3d_dense.mat")
x1_sparse, x2_sparse, f_sparse = load_dataset("data/data3d_sparse.mat")
x1_val, x2_val, f_val = load_dataset("data/data3d_validation.mat")
# AI CODE END ##################################################################


# solvers
def construct_basis(x1, x2, n):
    basis_columns = []
    for degree in range(n + 1):
        for x1_power in range(degree, -1, -1):
            x2_power = degree - x1_power
            basis_columns.append((x1**x1_power) * (x2**x2_power))
    # column_stack() returns an mxN matrix w/ columns of basis_columns
    return np.column_stack(basis_columns)


def overdetermined_solver(A, f):
    Q, R = np.linalg.qr(A, mode="reduced")
    return scipy.linalg.solve_triangular(R, Q.T @ f)


def underdetermined_solver(A, f):
    # note: s is a vector not diagonal matrix
    U, s, Vt = np.linalg.svd(A, full_matrices=False)
    c = np.zeros(A.shape[1])
    for i in range(len(s)):
        c += ((U[:, i] @ f) / s[i]) * Vt[i, :]
    return c


# part a
def plot_3d_fit(x1, x2, f, c, n, save_path):
    g1 = np.linspace(x1.min(), x1.max(), 60)
    g2 = np.linspace(x2.min(), x2.max(), 60)
    X1, X2 = np.meshgrid(g1, g2)
    P = (construct_basis(X1.ravel(), X2.ravel(), n) @ c).reshape(X1.shape)

    fig = plt.figure(figsize=(6.5, 5))
    ax = fig.add_subplot(111, projection="3d")
    ax.plot_surface(X1, X2, P, alpha=0.65, cmap="viridis", edgecolor="none")
    ax.scatter(x1, x2, f, color="black", s=25, label="Data")
    ax.set_xlabel("$x_1$")
    ax.set_ylabel("$x_2$")
    ax.set_zlabel("$f(x_1, x_2)$")
    plt.tight_layout()
    plt.savefig(save_path, dpi=600)
    plt.close()


def do_partA():
    datasets = [
        ("dense", "Dense Dataset", x1_dense, x2_dense, f_dense),
        ("sparse", "Sparse Dataset", x1_sparse, x2_sparse, f_sparse),
    ]

    for tag, label, x1, x2, f in datasets:
        for n in [2, 3, 4]:
            A = construct_basis(x1, x2, n)
            m, N = A.shape
            if m >= N:
                c = overdetermined_solver(A, f)
            if m < N:
                c = underdetermined_solver(A, f)

            plot_3d_fit(x1, x2, f, c, n, f"partA/{tag}_n{n}.png")


# part b
def do_partB():
    datasets = [
        ("Dense Dataset", x1_dense, x2_dense, f_dense),
        ("Sparse Dataset", x1_sparse, x2_sparse, f_sparse),
    ]

    f_val_norm = np.linalg.norm(f_val)

    for label, x1, x2, f in datasets:
        print(f"=== {label} (m = {len(f)}) ===")
        for n in [2, 3, 4]:
            A = construct_basis(x1, x2, n)
            m, N = A.shape

            if m >= N: c = overdetermined_solver(A, f)
            if m < N : c = underdetermined_solver(A, f)

            A_val = construct_basis(x1_val, x2_val, n)
            p_val = A_val @ c
            E = np.linalg.norm(p_val - f_val) / f_val_norm

            print(f"n = {n} | N = {N:2d} | Validation Error E = {E:.6e}")
        print()


# solving
do_partA()
do_partB()
