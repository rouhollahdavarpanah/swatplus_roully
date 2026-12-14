"""Add the three CO2 inputs to a stock SWAT+ rev 61 TxtInOut (copy in place).
codes.bsn: gs_LAI_method as last column; parameters.bsn: co2_ref and gs_b after co2;
plants.plt: q_lai after rsd_pctcov.  usage: add_co2_columns.py DIR METHOD CO2REF QLAI"""
import sys, os
d, meth, cref, q = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4]
def rw(fn, f):
    p = os.path.join(d, fn); L = open(p).read().split('\n'); open(p, 'w').write('\n'.join(f(L)))
def codes(L):
    L[1] = L[1].rstrip() + '  gs_LAI_method'; L[2] = L[2].rstrip() + '  ' + meth; return L
def prm(L):
    h = L[1].split(); v = L[2].split(); i = h.index('co2') + 1
    h[i:i] = ['co2_ref', 'gs_b']; v[i:i] = [cref, '0.66300']
    L[1] = ''.join(f'{x:>15s}' for x in h); L[2] = ''.join(f'{x:>15s}' for x in v); return L
def plants(L):
    h = L[1].split(); i = h.index('rsd_pctcov') + 1
    out = L[:1]; h.insert(i, 'q_lai'); out.append('  '.join(h))
    for line in L[2:]:
        t = line.split()
        if not t: out.append(line); continue
        t.insert(i, q); out.append('  '.join(t))
    return out
rw('codes.bsn', codes); rw('parameters.bsn', prm); rw('plants.plt', plants)
