problem_name = "test_a"

# spatial and angular discretization
region_boundaries = [0.0, 1.08]
region_materials = ["MOX_8p7"]

num_cells_per_region = [10]
legendre_order = 10

delta_xs = []
for i in range(len(num_cells_per_region)):
    dx_reg = (region_boundaries[i + 1] - region_boundaries[i]) / num_cells_per_region[i]
    delta_xs.append(dx_reg)

# boundary conditions
left_bc = "reflective"
right_bc = "reflective"

# tolerences
outer_tol_k = 1e-5
outer_tol_phi_rel = 1e-5
outer_tol_phi_abs = 1e-15

inner_tol_k = 1e-6
inner_tol_phi_rel = 1e-6
inner_tol_phi_abs = 1e-15

# cross-sections via C5G7 benchmark
mg_xs_dict = {
    "MOX_8p7": {
        "sigma_t": [1.83045e-1, 3.36705e-1, 5.00507e-1, 6.06174e-1, 5.02754e-1, 9.21028e-1, 9.55231e-1],
        "sigma_a": [9.48620e-3, 4.65560e-3, 3.62400e-2, 1.32720e-1, 2.08400e-1, 6.58700e-1, 6.90170e-1],
        "nu_f":    [2.90426e+00, 2.91795e+00, 2.86986e+00, 2.87491e+00, 2.87175e+00, 2.86752e+00, 2.87808e+00],
        "sigma_f": [8.67209e-3, 1.62426e-3, 1.02716e-2, 3.90447e-2, 1.92576e-2, 3.74888e-1, 4.30599e-1],
        "chi": [5.8791e-1, 4.1175078e-1, 3.391e-4, 1.2e-7, 0.0, 0.0, 0.0],
        "sigma_s": [
            [1.31504e-1, 4.20460e-2, 8.69720e-6, 5.19380e-9, 0.00000e+0, 0.00000e+0, 0.00000e+0],
            [0.00000e+0, 3.30403e-1, 1.64630e-3, 2.60060e-9, 0.00000e+0, 0.00000e+0, 0.00000e+0],
            [0.00000e+0, 0.00000e+0, 4.61792e-1, 2.47490e-3, 0.00000e+0, 0.00000e+0, 0.00000e+0],
            [0.00000e+0, 0.00000e+0, 0.00000e+0, 4.68021e-1, 5.43300e-3, 0.00000e+0, 0.00000e+0],
            [0.00000e+0, 0.00000e+0, 0.00000e+0, 1.85970e-4, 2.85771e-1, 8.39730e-3, 8.92800e-9],
            [0.00000e+0, 0.00000e+0, 0.00000e+0, 0.00000e+0, 2.39160e-3, 2.47614e-1, 1.23220e-2],
            [0.00000e+0, 0.00000e+0, 0.00000e+0, 0.00000e+0, 0.00000e+0, 8.96810e-3, 2.56093e-1],
        ],
    }
}
