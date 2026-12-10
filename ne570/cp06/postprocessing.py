from pathlib import Path

OUTP_PATH = Path("cases/1_varred/outp")

S_GAMMA = 46.65 * 3.7e10 * 0.93 * 0.85
W_EV_PER_IP = 34.8
E_CHARGE_C = 1.6e-19
PA_PER_AMP = 1.0e12


def get_last_tally_under_2pct(outp_path=OUTP_PATH):
    last_match = None

    for line in outp_path.read_text(encoding="utf-8", errors="replace").splitlines():
        parts = line.split()
        if len(parts) >= 3 and parts[0].isdigit():
            try:
                mean_val = float(parts[1])
                err_val = float(parts[2])
            except ValueError:
                continue
            if err_val <= 0.02:
                last_match = (mean_val, err_val)

    return last_match


def calc_current_pa(mean_mev_per_gamma, rel_error):
    ip_per_sec = mean_mev_per_gamma * (1.0e6 / W_EV_PER_IP) * S_GAMMA
    current_pa = ip_per_sec * E_CHARGE_C * PA_PER_AMP
    unc_pa = current_pa * rel_error
    return current_pa, unc_pa


mean_val, err_val = get_last_tally_under_2pct()
current_pa, unc_pa = calc_current_pa(mean_val, err_val)

print(f"*F8:P mean : {mean_val:.6e} MeV/gamma")
print(f"Rel. error : {err_val:.4f} ({err_val * 100:.2f}%)")
print(f"Current    : {current_pa:.3f} +/- {unc_pa:.3f} pA")
