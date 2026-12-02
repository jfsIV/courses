problem_name = "test_b"

# spatial discretization
pin_widths = [0.09, 1.08, 0.09]
pin_cells_count = [2, 10, 2]

mox_pin_mats = ["MOD", "MOX_FUEL", "MOD"]
u_pin_mats = ["MOD", "U_FUEL", "MOD"]

region_materials = mox_pin_mats * 8 + u_pin_mats * 8
delta_xs = [0.09] * len(region_materials)

region_boundaries = [0.0]
for pin_idx in range(16):
    x_start = pin_idx * sum(pin_widths)
    w0, w1, w2 = pin_widths
    region_boundaries.extend([
        x_start + w0,
        x_start + w0 + w1,
        x_start + w0 + w1 + w2
    ])

# angular discretization
legendre_order = 10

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

# cross-sections via project assignment
mg_xs_dict = {
    "MOX_FUEL": {
        "sigma_t": [0.2, 1.2],
        "sigma_a": [0.0, 0.3],
        "nu_f":    [0.0, 1.5],
        "sigma_f": [0.0, 0.3],
        "chi":     [1.0, 0.0],
        "sigma_s": [
            [0.185, 0.015],
            [0.0,   0.9],
        ],
    },
    "U_FUEL": {
        "sigma_t": [0.2, 1.0],
        "sigma_a": [0.0, 0.1],
        "nu_f":    [0.0, 1.5],
        "sigma_f": [0.0, 0.1],
        "chi":     [1.0, 0.0],
        "sigma_s": [
            [0.185, 0.015],
            [0.0,   0.9],
        ],
    },
    "MOD": {
        "sigma_t": [0.2, 1.1],
        "sigma_a": [0.0, 0.0],
        "nu_f":    [0.0, 0.0],
        "sigma_f": [0.0, 0.0],
        "chi":     [0.0, 0.0],
        "sigma_s": [
            [0.17, 0.03],
            [0.0,  1.1],
        ],
    },
}
