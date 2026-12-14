"""Compare all SWAT+ *.txt outputs of two run folders number by number (header/date lines ignored)."""
import sys, os, re, glob
a, b = sys.argv[1], sys.argv[2]
num = re.compile(r'^-?\d+(\.\d+)?([eE][-+]?\d+)?$')
nf = nv = 0; maxd = 0.; bad = []
for fa in sorted(glob.glob(os.path.join(a, '*.txt'))):
    fb = os.path.join(b, os.path.basename(fa))
    if not os.path.exists(fb): bad.append('missing ' + fb); continue
    La = open(fa, errors='ignore').read().split('\n')[1:]; Lb = open(fb, errors='ignore').read().split('\n')[1:]
    if len(La) != len(Lb): bad.append(f'{os.path.basename(fa)} line count {len(La)} vs {len(Lb)}'); continue
    nf += 1
    for x, y in zip(La, Lb):
        for s, t in zip(x.split(), y.split()):
            if num.match(s) and num.match(t):
                nv += 1; d = abs(float(s) - float(t)); maxd = max(maxd, d)
                if d > 0: bad.append(f'{os.path.basename(fa)}: {s} vs {t}') if len(bad) < 10 else None
            elif s != t and len(bad) < 10: bad.append(f'{os.path.basename(fa)} text: {s} vs {t}')
print(f'files compared {nf}, numbers compared {nv}, max abs difference {maxd}')
for x in bad[:10]: print('  ', x)
