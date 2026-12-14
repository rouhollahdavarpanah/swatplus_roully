"""Verify swatplus_rel.exe against swatplus_diag.exe on run 2_face_m4_cropspec_0550, shortened to 2003-2008.

Run on the computer that has CO2_final_runs (00_model_baseline + 01_setup) and swatplus_rel.exe:
    python verify_release.py
    python verify_release.py --root D:\\CO2_final_runs_copy --rel C:\\path\\swatplus_rel.exe   (other locations)
Writes verify_report.csv and verify_report.txt next to this script.
"""
import argparse, hashlib, os, shutil, subprocess, sys, time

HERE = os.path.dirname(os.path.abspath(__file__))
ap = argparse.ArgumentParser()
ap.add_argument("--root", default=r"C:\Users\RouhollahD\Desktop\CO2_final_runs")
ap.add_argument("--rel", default=os.path.join(HERE, "swatplus_rel.exe"))
ap.add_argument("--work", default=None, help="work folder (default <root>\\verify_release)")
a = ap.parse_args()

BASE = os.path.join(a.root, "00_model_baseline")
SETUP = os.path.join(a.root, "01_setup")
WORK = a.work or os.path.join(a.root, "verify_release")
DIAG = os.path.join(BASE, "swatplus_diag.exe")
DIAG_MD5_EXPECTED = "aafeb5dd27ffe002480f6f125f7d9b64"
FILES = ["basin_wb_aa.txt", "basin_wb_yr.txt", "crop_yld_aa.txt", "basin_crop_yld_aa.txt"]
TOL_REL = 1e-4          # 0.01 %

# run 2_face_m4_cropspec_0550 exactly as run_all.py prepared it
RUN = dict(plants="plants_cropspec.plt", co2="const_0550.cli", print="print_pwday.prt", method=4, co2_ref="375")
TIME_SIM = ("time.sim: verification run 2003-2008 (nyskip 3 in print.prt)\n"
            "day_start  yrc_start   day_end   yrc_end      step  \n"
            "        0       2003         0      2008         0  \n")

def md5(p):
    h = hashlib.md5()
    with open(p, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""): h.update(b)
    return h.hexdigest()

def set_column(path, colname, value, data_line=2):          # same logic as run_all.py
    raw = open(path, "rb").read().decode("latin-1")
    eol = "\r\n" if "\r\n" in raw else "\n"
    lines = raw.split(eol)
    hdr = lines[1].split(); i = hdr.index(colname)
    toks = lines[data_line].split(); old = toks[i]; toks[i] = str(value)
    lines[data_line] = "  ".join(toks)
    open(path, "wb").write(eol.join(lines).encode("latin-1"))
    return old

def prepare(wd, exe):
    if os.path.isdir(wd): shutil.rmtree(wd)
    os.makedirs(wd)
    for n in os.listdir(BASE):
        if n.lower().endswith(".exe"): continue
        shutil.copy2(os.path.join(BASE, n), os.path.join(wd, n))
    shutil.copy2(os.path.join(SETUP, RUN["plants"]), os.path.join(wd, "plants.plt"))
    shutil.copy2(os.path.join(SETUP, "co2", RUN["co2"]), os.path.join(wd, "co2.cli"))
    shutil.copy2(os.path.join(SETUP, RUN["print"]), os.path.join(wd, "print.prt"))
    open(os.path.join(wd, "time.sim"), "w").write(TIME_SIM)
    set_column(os.path.join(wd, "codes.bsn"), "gs_LAI_method", RUN["method"])
    set_column(os.path.join(wd, "parameters.bsn"), "co2_ref", RUN["co2_ref"])
    shutil.copy2(exe, os.path.join(wd, os.path.basename(exe)))
    return os.path.join(wd, os.path.basename(exe))

def run(exe, wd):
    t0 = time.perf_counter()
    p = subprocess.run([exe], cwd=wd, capture_output=True, text=True)
    sec = time.perf_counter() - t0
    if p.returncode != 0 or not os.path.isfile(os.path.join(wd, "basin_wb_yr.txt")):
        print((p.stdout or "")[-2000:], (p.stderr or "")[-2000:])
        sys.exit(f"run failed: {exe} (exit {p.returncode})")
    return sec

def isnum(t):
    try: float(t); return True
    except ValueError: return False

def compare(f1, f2):
    """Token-by-token comparison of two SWAT+ output tables. Returns {column: [max_abs, max_rel, n]}."""
    L1 = open(f1, errors="replace").read().splitlines()
    L2 = open(f2, errors="replace").read().splitlines()
    if len(L1) != len(L2): print(f"  WARNING {os.path.basename(f1)}: {len(L1)} vs {len(L2)} lines")
    header, res = None, {}
    for x, y in zip(L1, L2):
        tx, ty = x.split(), y.split()
        if not tx: continue
        if tx[0].lower() in ("jday", "year") and header is None:        # column header line
            header = tx; continue
        if not isnum(tx[0]):                                            # title, units or label line
            continue
        for i, (u, v) in enumerate(zip(tx, ty)):
            if not (isnum(u) and isnum(v)):
                if u != v: res.setdefault(f"text@{i}", [0, 0, 0])[2] += 1
                continue
            u, v = float(u), float(v)
            col = header[i] if header and i < len(header) else f"col{i}"
            d = abs(u - v); m = max(abs(u), abs(v))
            r = d / m if m > 0 else 0.0
            e = res.setdefault(col, [0.0, 0.0, 0])
            e[0] = max(e[0], d); e[1] = max(e[1], r); e[2] += 1
    return res

if __name__ == "__main__":
    for p in (DIAG, a.rel, BASE, SETUP):
        if not os.path.exists(p): sys.exit(f"not found: {p}")
    dm = md5(DIAG)
    print("swatplus_diag.exe md5", dm, "(expected)" if dm == DIAG_MD5_EXPECTED else f"(EXPECTED {DIAG_MD5_EXPECTED})")
    print("swatplus_rel.exe  md5", md5(a.rel))
    times = {}
    for tag, exe in (("diag", DIAG), ("rel", a.rel)):
        wd = os.path.join(WORK, tag)
        print(f"preparing and running {tag} in {wd} ...", flush=True)
        times[tag] = run(prepare(wd, exe), wd)
        print(f"  {tag}: {times[tag]:.1f} s")
    rows, worst = [], 0.0
    for fn in FILES:
        f1, f2 = os.path.join(WORK, "diag", fn), os.path.join(WORK, "rel", fn)
        if not (os.path.isfile(f1) and os.path.isfile(f2)):
            print(f"  missing {fn}"); continue
        for col, (dabs, drel, n) in compare(f1, f2).items():
            rows.append((fn, col, dabs, drel * 100, n))
            if not col.startswith("text@"): worst = max(worst, drel)
    with open(os.path.join(HERE, "verify_report.csv"), "w") as f:
        f.write("file,column,max_abs_diff,max_rel_diff_pct,n_values\n")
        for r in rows: f.write(f"{r[0]},{r[1]},{r[2]:.6g},{r[3]:.6g},{r[4]}\n")
    out = [f"run 2_face_m4_cropspec_0550 shortened to 2003-2008 (output 2006-2008)",
           f"run time: diag {times['diag']:.1f} s, rel {times['rel']:.1f} s, speed-up x{times['diag'] / times['rel']:.1f}",
           f"largest relative difference over all numeric columns: {worst * 100:.6f} %",
           "RESULT: " + ("ACCEPTED (all < 0.01 %)" if worst < TOL_REL and not any(r[1].startswith('text@') for r in rows)
                         else "NOT ACCEPTED, see verify_report.csv"),
           "", "file              column           max_abs      max_rel_%"]
    for r in sorted(rows, key=lambda r: -r[3])[:25]:
        out.append(f"{r[0]:17s} {r[1]:15s} {r[2]:11.4g} {r[3]:12.6f}")
    txt = "\n".join(out); print("\n" + txt)
    open(os.path.join(HERE, "verify_report.txt"), "w").write(txt + "\n")
