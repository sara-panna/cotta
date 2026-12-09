#!/usr/bin/env python3
"""run every examples/*.pipe: compile, run, compare stdout with '// expect:' and require live=0"""
import glob, os, re, subprocess, sys, tempfile, time
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ok = bad = 0
for path in sorted(glob.glob(os.path.join(ROOT, 'examples', '*.pipe'))):
    src = open(path).read()
    exp = re.search(r'^\(\* expect: (.*) \*\)$', src, re.M).group(1).strip()
    flags = (re.search(r'^\(\* flags: (.*) \*\)$', src, re.M) or [None, ''])[1].split()
    envs = [{}] + ([{'PN_THREADS': '4'}] if '--parallel' in flags else [])
    with tempfile.TemporaryDirectory() as d:
        c, exe = os.path.join(d, 'p.c'), os.path.join(d, 'p')
        r = subprocess.run([sys.executable, os.path.join(ROOT, 'pipec.py'), path, '-o', c] + flags, capture_output=True, text=True)
        if r.returncode: print(f'FAIL {os.path.basename(path)}: compile\n{r.stderr}'); bad += 1; continue
        r = subprocess.run(['gcc', '-O2', '-std=gnu11', '-pthread', '-Wall', '-Wno-unused', c, '-o', exe, '-lm'], capture_output=True, text=True)
        if r.returncode: print(f'FAIL {os.path.basename(path)}: gcc\n{r.stderr}'); bad += 1; continue
        for env in envs:
            t = time.time()
            r = subprocess.run([exe], capture_output=True, text=True, env={**os.environ, 'PN_STATS': '1', **env})
            dt = time.time() - t
            live = re.search(r'live=(-?\d+)', r.stderr)
            good = r.stdout.strip() == exp and live and live.group(1) == '0'
            tag = f" [{','.join(f'{k}={v}' for k,v in env.items())}]" if env else ''
            stats = re.search(r'allocs=(\d+).*offloaded=(\d+)', r.stderr)
            print(('ok   ' if good else 'FAIL ') + os.path.basename(path) + tag + f'  {dt*1000:.0f}ms  allocs={stats.group(1) if stats else "?"} offloaded={stats.group(2) if stats else "?"}')
            if not good: print('   got:', r.stdout.strip()[:200], '| expected:', exp, '|', r.stderr.strip()[:300]); bad += 1
            else: ok += 1
# negative tests: these must be rejected by the type checker
neg = {
 'width':      ('main := (1 | 2) -> #2;', 'width'),
 'branch-arms':('main := 3 -> (_ > 1)? -> { 1 ; <> };', 'unify'),
 'stream-map': ('main := (1 -> (_ + 1)^) -> (_ * _)*;', 'unify'),
 'infinite':   ('bad := rec ( (_ | rec) );\nmain := 1 -> bad;', 'infinite'),
 'float-int':  ('main := (1 | 2.0) -> (+);', 'unify'),
 'sig-mismatch': ('f : Int => Float;\nf := _ + 1;\nmain := 1 -> f;', 'sig'),
 'sig-too-general': ('f : A => A;\nf := (_ + 1);\nmain := 1 -> f;', 'general'),
 'unbound-field': ('g : (x: Int | y: Int) => Int;\ng := fn u -> u.z;\nmain := (1 | 2) -> g;', 'field'),
 'app-unspecified': ('f := (_ + 1);\nmain := f 3;', 'juxtaposition'),
}
for name, (src, _) in neg.items():
    with tempfile.NamedTemporaryFile('w', suffix='.pipe', delete=False) as f: f.write(src)
    r = subprocess.run([sys.executable, os.path.join(ROOT, 'pipec.py'), f.name, '-o', '/dev/null'], capture_output=True, text=True)
    rejected = r.returncode != 0 and ('type error' in r.stderr or 'juxtaposition' in r.stderr)
    print(('ok   ' if rejected else 'FAIL ') + f'reject:{name}  ' + (r.stderr.strip().splitlines()[0].split("type error")[-1] if r.stderr.strip() else '(accepted!)'))
    ok += rejected; bad += (not rejected)
print(f'\n{ok} passed, {bad} failed'); sys.exit(1 if bad else 0)
