#!/usr/bin/env python3
"""pipec -- Pipeline Notation v3.1  ->  standalone C11

  pipeparse : lex / parse (spec grammar) / desugar to Core (6 atoms + names)
  pipetypes : HM inference, signatures, aliases, labels, coinductive box-guarded types
  pipec     : lower (ANF, virtual bundles, sensor/branch fusion, flat closures with free variables)
              -> tail jumps -> scalarize (unpack) -> reuse tokens -> Perceus (dup/drop) -> C
"""
import sys, os, argparse, subprocess
from collections import Counter

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
from pipeparse import PipeError, parse_all, refs, static_sum, pat_names   # noqa: E402


# =============================================================================
# 1. ANF IR
# =============================================================================
class Tup:                      # virtual (not yet allocated) bundle
    __slots__ = ('items',)
    def __init__(s, items): s.items = items


class Let:
    __slots__ = ('y', 'op', 'args', 'reuse')
    def __init__(s, y, op, args): s.y, s.op, s.args, s.reuse = y, op, list(args), None


class Unpack:
    __slots__ = ('ys', 'tk', 'a')
    def __init__(s, ys, tk, a): s.ys, s.tk, s.a = ys, tk, a


class Case:
    __slots__ = ('y', 'op', 'args', 'arms')
    def __init__(s, y, op, args, arms): s.y, s.op, s.args, s.arms = y, op, list(args), arms


class Dup:
    __slots__ = ('v',)
    def __init__(s, v): s.v = v


class Drop(Dup): pass
class DropTok(Dup): pass


class Block:
    def __init__(s): s.stmts, s.term = [], None      # term: (kind, [atoms]) kind in ret / yield / jump


class Fn:
    def __init__(s, name, param, kind):
        s.name, s.param, s.kind, s.blk, s.params = name, param, kind, Block(), [param]


ALLOC = {'mktup', 'mkcons', 'mkinj', 'mksense_cons', 'mksense_nil', 'mksense_test', 'mkbox'}
PRIM_C = {'+': 'PN_ADD', '-': 'PN_SUB', '*': 'PN_MUL', '/': 'PN_DIV', '%': 'PN_MOD', '==': 'PN_EQ',
          '!=': 'PN_NE', '<': 'PN_LT', '<=': 'PN_LE', '>': 'PN_GT', '>=': 'PN_GE', '>>': 'PN_SHR', '<<': 'PN_SHL',
          '+.': 'PN_FADD', '-.': 'PN_FSUB', '*.': 'PN_FMUL', '/.': 'PN_FDIV', '^': 'PN_FPOW',
          '<.': 'PN_FLT', '>.': 'PN_FGT', '=.': 'PN_FEQ', '&&': 'PN_AND', '||': 'PN_OR'}
PRIM1_C = {'sqrt': 'PN_FSQRT', 'floatToBits': 'PN_F2BITS', 'bitsToFloat': 'PN_BITS2F'}
FOLDABLE = {'+', '-', '*', '/', '%', '==', '!=', '<', '<=', '>', '>='}


def wrap63(x): return ((x + (1 << 62)) % (1 << 63)) - (1 << 62)


def fold_prim(op, a, b):
    if op in ('/', '%'):
        if b == 0: return None
        q = abs(a) // abs(b)
        q = q if (a >= 0) == (b >= 0) else -q
        return wrap63(q if op == '/' else a - b * q)
    return wrap63({'+': a + b, '-': a - b, '*': a * b, '==': int(a == b), '!=': int(a != b),
                   '<': int(a < b), '<=': int(a <= b), '>': int(a > b), '>=': int(a >= b)}[op])


def mangle(name): return 'd_' + name.replace("'", '_q')


# =============================================================================
# 2. Core analyses
# =============================================================================
def fvs(t, bound, rk):
    """free local names of a Core term.  `recall` implicitly uses the enclosing rec's capture keys (rk)."""
    k = t[0]
    if k == 'var': return set() if t[1] in bound else {t[1]}
    if k == 'recall': return set(rk)
    if k == 'field': return fvs(t[1], bound, rk)
    if k == 'lam': return fvs(t[2], bound | set(pat_names(t[1])), rk)
    if k == 'seq':
        out, b = set(), set(bound)
        for s in t[1]:
            out |= fvs(s, b, rk)
            if s[0] == 'lbl': b |= {l for l in s[1] if l}
        return out
    if k == 'rec': return fvs(t[1], bound, ())
    if k == 'par': return set().union(*[fvs(l, bound, rk) for l in t[1]])
    if k == 'lbl': return set().union(*[fvs(l, bound, rk) for l in t[2]])
    if k == 'br': return fvs(t[1], bound, rk) | fvs(t[2], bound, rk)
    if k in ('box', 'pred'): return fvs(t[1], bound, rk)
    return set()


def uses_input(t):
    """flat-closure trimming: does a box body read its captured input at all?"""
    k = t[0]
    if k in ('const', 'flt', 'str', 'unit', 'nil', 'var'): return False
    if k == 'field': return uses_input(t[1])
    if k == 'seq': return uses_input(t[1][0])
    if k == 'par': return any(uses_input(l) for l in t[1])
    if k == 'lbl': return any(uses_input(l) for l in t[2])
    if k == 'box': return uses_input(t[1])
    return True


def is_heavy(t):
    k = t[0]
    if k in ('call', 'rec', 'recall', 'force'): return True
    if k == 'box': return False
    for x in t[1:]:
        if isinstance(x, tuple) and x and isinstance(x[0], str) and is_heavy(x): return True
        if isinstance(x, list) and any(isinstance(y, tuple) and y and isinstance(y[0], str) and is_heavy(y) for y in x):
            return True
    return False


# =============================================================================
# 3. Lowering: Core -> ANF
# =============================================================================
MISSING = object()


class Env:
    """lexical environment of one lifted function (names -> abstract values valid in that function)"""
    __slots__ = ('vars', 'parent')
    def __init__(self, vars, parent=None): self.vars, self.parent = vars, parent
    def extend(self, d): return Env(d, self)
    def find(self, name):
        e = self
        while e is not None:
            if name in e.vars: return e.vars[name]
            e = e.parent
        return MISSING


class FnCtx:
    def __init__(self): self.extras, self.outer = [], []    # child params / matching atoms in the parent


class RecInfo:
    def __init__(self, name, keys): self.name, self.keys = name, keys


def leaves(v):
    if isinstance(v, Tup): return [x for i in v.items for x in leaves(i)]
    return [v] if isinstance(v, str) else []


class Lowerer:
    def __init__(self, parallel=False):
        self.parallel, self.fns, self.table, self.scalar = parallel, [], [], set()
        self.n, self.blk, self.recs = 0, None, []

    def fresh(self, p='t'):
        self.n += 1; return f'{p}{self.n}'

    def emit(self, s): self.blk.stmts.append(s)

    def let(self, op, args, scalar=False):
        y = self.fresh(); self.emit(Let(y, op, args))
        if scalar: self.scalar.add(y)
        return y

    def mat(self, v):
        if isinstance(v, Tup):
            items = [self.mat(i) for i in v.items]
            if len(items) > 6: raise PipeError('a bundle wider than 6 lanes is not supported')
            return self.let(('mktup',), items)
        return v

    # -- function lifting with flat closures --------------------------------------
    def capture(self, fc, v):
        if isinstance(v, Tup): return Tup([self.capture(fc, i) for i in v.items])
        if isinstance(v, str):
            p = self.fresh('e'); fc.extras.append(p); fc.outer.append(v)
            if v in self.scalar: self.scalar.add(p)
            return p
        return v

    def lift(self, body, kind, env, cname=None):
        self.n += 1
        name = cname or f'{kind}{self.n}'
        fc, root = FnCtx(), Env({})
        fn = Fn(name, self.fresh('x'), kind)
        rk = tuple(self.recs[-1].keys) if (self.recs and kind != 'rec') else ()
        names = sorted(fvs(body, frozenset(), rk)) if kind != 'def' else []
        got = []
        for nm in names:
            v = env.find(nm)
            if v is MISSING: continue
            root.vars[nm] = self.capture(fc, v); got.append(nm)
        info = None
        if kind == 'rec':
            keys = []
            for nm in got:
                key = f'$rec{self.n}.{nm}'; root.vars[key] = root.vars[nm]; keys.append(key)
            info = RecInfo(name, keys); self.recs.append(info)
        saved = self.blk; self.blk = fn.blk
        try:
            r = self.low(body, fn.param, root)
            self.blk.term = ('ret', [self.mat(r)])
        finally:
            self.blk = saved
            if info: self.recs.pop()
        fn.params = [fn.param] + fc.extras
        tailify(fn.blk, name)
        self.fns.append(fn)
        return fn, fc

    def lane_wrapper(self, fn, nextra):
        w = Fn(self.fresh('lanew'), self.fresh('a'), 'lanew')
        ys = []
        for i in range(nextra + 1):
            y = self.fresh('w'); w.blk.stmts.append(Let(y, ('proj', i), [w.param])); ys.append(y)
        r = self.fresh('w'); w.blk.stmts.append(Let(r, ('call', fn.name), ys))
        w.blk.term = ('ret', [r]); w.params = [w.param]
        self.fns.append(w)
        return w.name

    # -- term lowering ---------------------------------------------------------------
    def low(self, t, inp, env):
        k = t[0]
        if k == 'id': return inp
        if k == 'const': return ('i', t[1])
        if k == 'flt': return ('f', t[1])
        if k == 'unit': return ('unit',)
        if k == 'nil': return ('nil',)
        if k == 'str':
            acc = ('nil',)
            for ch in reversed(t[1]): acc = self.let(('mkcons',), [('i', ord(ch)), acc])
            return acc
        if k == 'var':
            v = env.find(t[1])
            if v is MISSING: raise PipeError(f"internal: unbound variable '{t[1]}'")
            return v
        if k == 'field':
            val = self.low(t[1], inp, env)
            if t[3][0] is None: raise PipeError("field access needs the type checker (don't use --no-typecheck)")
            return self.low_proj(t[3][0], val)
        if k == 'lam':
            vars_ = {}; self.bind_pat(t[1], inp, vars_)
            return self.low(t[2], inp, env.extend(vars_))
        if k == 'proj': return self.low_proj(t[1], inp)
        if k == 'seq': return self.low_seq_env(t[1], inp, env)[0]
        if k == 'par': return self.low_par(t[1], inp, env)
        if k == 'lbl': return self.low_par(t[2], inp, env)
        if k == 'br': return self.low_branch(('id',), t, inp, env)
        if k == 'prim': return self.low_prim(t[1], inp)
        if k == 'prim1': return self.let(('prim1', t[1]), [self.mat(inp)], scalar=True)
        if k == 'cons':
            if isinstance(inp, Tup) and len(inp.items) == 2:
                return self.let(('mkcons',), [self.mat(i) for i in inp.items])
            return self.let(('tocons',), [self.mat(inp)])
        if k == 'mklist':
            n = t[1]
            if n == 1: elems = [inp]
            elif isinstance(inp, Tup): elems = inp.items
            else: elems = [self.low_proj(i, inp) for i in range(n)]
            acc = ('nil',)
            for e in reversed(elems): acc = self.let(('mkcons',), [self.mat(e), acc])
            return acc
        if k == 'sense': return self.let(('mksense_' + t[1],), [self.mat(inp)])
        if k == 'pred':
            r = self.low(t[1], inp, env)
            return self.let(('mksense_test',), [r, self.mat(inp)])
        if k == 'box':
            ui = uses_input(t[1])
            fn, fc = self.lift(t[1], 'box', env)
            idx = len(self.table); self.table.append((fn.name, ui, len(fc.extras)))
            args = ([self.mat(inp)] if ui else []) + fc.outer
            if len(args) > 6: raise PipeError('a box captures at most 6 values (input + free variables)')
            return self.let(('mkbox', idx, len(args)), args)
        if k == 'force': return self.let(('force',), [self.mat(inp)])
        if k == 'rec':
            fn, fc = self.lift(t[1], 'rec', env)
            return self.let(('call', fn.name), [self.mat(inp)] + fc.outer)
        if k == 'recall':
            if not self.recs: raise PipeError("'rec' used outside of a rec ( ... ) body")
            info = self.recs[-1]
            args = [self.mat(inp)]
            for key in info.keys: args += leaves(env.find(key))
            return self.let(('call', info.name), args)
        if k == 'call': return self.let(('call', mangle(t[1])), [self.mat(inp)])
        if k == 'inj': return self.let(('mkinj', t[1]), [self.mat(inp)])
        raise PipeError(f'internal: cannot lower {k}')

    def bind_pat(self, pat, val, vars_):
        k = pat[0]
        if k == 'pid': vars_[pat[1]] = val
        elif k == 'ptup':
            for i, p in enumerate(pat[1]):
                if not pat_names(p): continue
                if isinstance(val, Tup):
                    if i >= len(val.items): raise PipeError('pattern is wider than the bundle it destructures')
                    sub = val.items[i]
                else:
                    sub = self.low_proj(i, val)
                self.bind_pat(p, sub, vars_)

    def low_proj(self, i, inp):
        if isinstance(inp, Tup):
            if i >= len(inp.items): raise PipeError(f'#{i} applied to a bundle of width {len(inp.items)}')
            return inp.items[i]
        if not isinstance(inp, str): raise PipeError(f'#{i} applied to a non-bundle constant')
        return self.let(('proj', i), [inp])

    def low_seq_env(self, stages, inp, env):
        cur, i = inp, 0
        while i < len(stages):
            s = stages[i]
            if i + 1 < len(stages) and stages[i + 1][0] == 'br':
                cur = self.low_branch(s, stages[i + 1], cur, env); i += 2; continue
            if s[0] == 'lbl':
                if any(static_sum(l) for l in s[2]): raise PipeError('a labeled bundle cannot contain a sensor lane')
                cur = self.low_par(s[2], cur, env)
                vars_ = {lab: (cur.items[j] if isinstance(cur, Tup) else self.low_proj(j, cur))
                         for j, lab in enumerate(s[1]) if lab is not None}
                env = env.extend(vars_)
            else:
                cur = self.low(s, cur, env)
            i += 1
        return cur, env

    def low_prim(self, op, inp):
        if isinstance(inp, Tup) and len(inp.items) == 2:
            a, b = [self.mat(i) for i in inp.items]
        else:
            a, b = self.low_proj(0, inp), self.low_proj(1, inp)
        if op in FOLDABLE and isinstance(a, tuple) and a[0] == 'i' and isinstance(b, tuple) and b[0] == 'i':
            v = fold_prim(op, a[1], b[1])
            if v is not None: return ('i', v)
        return self.let(('prim', op), [a, b], scalar=True)

    def low_par(self, lanes, inp, env):
        if any(static_sum(l) for l in lanes):          # sum lane: materialise via branch
            return self.low_branch(('par', lanes), ('br', ('inj', 0), ('inj', 1)), inp, env)
        if self.parallel:
            heavy = [i for i, l in enumerate(lanes) if is_heavy(l)]
            if len(heavy) >= 2:
                x = self.mat(inp)
                res, tasks = {}, {}
                for i in heavy[:-1]:
                    fn, fc = self.lift(lanes[i], 'lane', env)
                    if len(fc.outer) + 1 > 6: continue                 # too many captures: run inline
                    if fc.outer:
                        a = self.let(('mktup',), [x] + fc.outer); target = self.lane_wrapper(fn, len(fc.outer))
                    else:
                        a, target = x, fn.name
                    t = self.fresh('tk'); self.scalar.add(t)
                    self.emit(Let(t, ('spawn', target), [a])); tasks[i] = t
                for i, l in enumerate(lanes):
                    if i not in tasks: res[i] = self.low(l, x, env)
                for i, t in tasks.items(): res[i] = self.let(('join',), [t])
                return Tup([res[i] for i in range(len(lanes))])
        return Tup([self.low(l, inp, env) for l in lanes])

    # -- sensors + branch fusion (the distributive law, applied structurally) ----------
    def sum_info(self, t, inp, env):
        k = t[0]
        if k == 'sense':
            return 'sense_' + t[1], [self.mat(inp)], (lambda tag, b: b if b is not None else ('unit',))
        if k == 'pred':
            r = self.low(t[1], inp, env)
            return 'test', [r], (lambda tag, b: inp)
        if k == 'lam':
            vars_ = {}; self.bind_pat(t[1], inp, vars_)
            return self.sum_info(t[2], inp, env.extend(vars_))
        if k == 'seq':
            cur, env2 = self.low_seq_env(t[1][:-1], inp, env) if len(t[1]) > 1 else (inp, env)
            return self.sum_info(t[1][-1], cur, env2)
        if k == 'par':
            lanes = t[1]
            j = next(i for i, l in enumerate(lanes) if static_sum(l))
            others = {i: self.low(l, inp, env) for i, l in enumerate(lanes) if i != j}
            op, args, pf = self.sum_info(lanes[j], inp, env)
            def payload(tag, b):
                p = pf(tag, b)
                return Tup([others[i] if i != j else p for i in range(len(lanes))])
            return op, args, payload
        a = self.mat(self.low(t, inp, env))              # dynamic: runtime unbox (+ distribution)
        return 'unbox', [a], (lambda tag, b: b)

    def low_branch(self, prod, br, inp, env):
        op, args, mkarm = self.sum_info(prod, inp, env)
        y = self.fresh('j')
        arms = []
        for tag, body in ((0, br[1]), (1, br[2])):
            if op == 'test': binder = None
            elif op == 'sense_cons': binder = self.fresh('p') if tag == 0 else None
            elif op == 'sense_nil': binder = self.fresh('p') if tag == 1 else None
            else: binder = self.fresh('p')
            blk = Block(); saved = self.blk; self.blk = blk
            try:
                r = self.low(body, mkarm(tag, binder), env)
                blk.term = ('yield', [self.mat(r)])
            finally:
                self.blk = saved
            arms.append([binder, blk])
        self.emit(Case(y, op, args, arms))
        return y


# =============================================================================
# 4. Tail jumps, scalarisation, reuse tokens, Perceus
# =============================================================================
def tailify(blk, fname):
    t = blk.term
    if not t or t[0] != 'ret' or not blk.stmts: return
    a, last = t[1][0], blk.stmts[-1]
    if isinstance(last, Let) and last.y == a and last.op == ('call', fname):
        blk.stmts.pop(); blk.term = ('jump', list(last.args))
    elif isinstance(last, Case) and last.y == a:
        for _, arm in last.arms:
            arm.term = ('ret', arm.term[1]); tailify(arm, fname)
        last.y = None; blk.term = None


def walk_atoms(blk, f):
    for s in blk.stmts:
        if isinstance(s, Let): s.args = [f(a) for a in s.args]
        elif isinstance(s, Case):
            s.args = [f(a) for a in s.args]
            for _, arm in s.arms: walk_atoms(arm, f)
        elif isinstance(s, Unpack): s.a = f(s.a)
    if blk.term: blk.term = (blk.term[0], [f(a) for a in blk.term[1]])


def scalarize(fn, sc):
    """variables used only through #i  ->  one Unpack (Move-on-Unique + reuse token)"""
    for _ in range(6):
        projs, other = {}, Counter()

        def scan(blk):
            for s in blk.stmts:
                if isinstance(s, Let):
                    if s.op[0] == 'proj' and isinstance(s.args[0], str):
                        projs.setdefault(s.args[0], []).append(s)
                    else:
                        for a in s.args:
                            if isinstance(a, str): other[a] += 1
                elif isinstance(s, Case):
                    for a in s.args:
                        if isinstance(a, str): other[a] += 1
                    for _, arm in s.arms: scan(arm)
                elif isinstance(s, Unpack): other[s.a] += 1
            if blk.term:
                for a in blk.term[1]:
                    if isinstance(a, str): other[a] += 1
        scan(fn.blk)
        elig = {v: l for v, l in projs.items() if other[v] == 0 and v not in sc}
        for v in list(elig):                       # nested projections: one level per round
            for s in elig[v]: elig.pop(s.y, None)
        if not elig: break
        width = {v: max(s.op[1] for s in l) + 1 for v, l in elig.items()}
        subst = {s.y: f'{v}_{s.op[1]}' for v, l in elig.items() for s in l}
        mk = lambda v: Unpack([f'{v}_{i}' for i in range(width[v])], 'k_' + v, v)

        def rewrite(blk, pre):
            new = [mk(v) for v in pre if v in elig]
            for s in blk.stmts:
                if isinstance(s, Let):
                    if s.op[0] == 'proj' and isinstance(s.args[0], str) and s.args[0] in elig: continue
                    new.append(s)
                    if s.y in elig: new.append(mk(s.y))
                elif isinstance(s, Case):
                    for b, arm in s.arms: rewrite(arm, [b] if b else [])
                    new.append(s)
                    if s.y and s.y in elig: new.append(mk(s.y))
                elif isinstance(s, Unpack):
                    new.append(s)
                    new += [mk(y) for y in s.ys if y in elig]
                else:
                    new.append(s)
            blk.stmts = new
        rewrite(fn.blk, fn.params)

        def sub(a):
            while isinstance(a, str) and a in subst: a = subst[a]
            return a
        walk_atoms(fn.blk, sub)


def assign_reuse(blk, outer):
    """FBIP: pair each Unpack token with a later allocation; DropTok on arms that don't use it"""
    avail, created, used = list(outer), [], set()
    last = len(blk.stmts) - 1
    for idx, s in enumerate(blk.stmts):
        if isinstance(s, Unpack):
            avail.append(s.tk); created.append(s.tk)
        elif isinstance(s, Let) and s.op[0] in ALLOC and avail:
            s.reuse = avail.pop()
            if s.reuse in outer: used.add(s.reuse)
        elif isinstance(s, Case):
            per = [assign_reuse(arm, avail) for _, arm in s.arms]
            terminal = (idx == last and blk.term is None)
            U = set().union(*per) | (set(avail) if terminal else set())
            for (_, arm), c in zip(s.arms, per):
                for tk in avail:
                    if tk in U and tk not in c: arm.stmts.insert(0, DropTok(tk))
            used |= (U & set(outer))
            avail = [tk for tk in avail if tk not in U]
    if blk.term is not None:
        for tk in avail:
            if tk in created: blk.stmts.append(DropTok(tk))
    return used


def consume(args, live_after, sc):
    cnt = Counter(a for a in args if isinstance(a, str) and a not in sc)
    dups = []
    for v, c in cnt.items():
        dups += [v] * (c - 1 + (1 if v in live_after else 0))
    return dups, set(live_after) | set(cnt)


def perceus_block(blk, live_out, sc):
    """precise RC insertion: every op consumes its args; dup if still live, drop if dead"""
    live = set(live_out)
    groups = []
    if blk.term:
        dups, live = consume(blk.term[1], live, sc)
        groups.append([Dup(v) for v in dups])
    for s in reversed(blk.stmts):
        if isinstance(s, Let):
            after = []
            if s.y in live: live.discard(s.y)
            elif s.y not in sc: after = [Drop(s.y)]
            dups, live = consume(s.args, live, sc)
            groups.append([Dup(v) for v in dups] + [s] + after)
        elif isinstance(s, Unpack):
            after = []
            for y in s.ys:
                if y in live: live.discard(y)
                else: after.append(Drop(y))
            dups, live = consume([s.a], live, sc)
            groups.append([Dup(v) for v in dups] + [s] + after)
        elif isinstance(s, Case):
            live_after = set(live); after = []
            if s.y is not None:
                if s.y in live_after: live_after.discard(s.y)
                elif s.y not in sc: after = [Drop(s.y)]
            lis = []
            for b, arm in s.arms:
                li = perceus_block(arm, live_after, sc)
                if b is not None:
                    if b in li: li.discard(b)
                    else: arm.stmts.insert(0, Drop(b))
                lis.append(li)
            union = set().union(*lis) | live_after
            for (_, arm), li in zip(s.arms, lis):
                for v in sorted(union - li): arm.stmts.insert(0, Drop(v))
            dups, live = consume(s.args, union, sc)
            groups.append([Dup(v) for v in dups] + [s] + after)
        else:
            groups.append([s])                      # DropTok etc.
    blk.stmts = [x for g in reversed(groups) for x in g]
    return live


# =============================================================================
# 5. C emission
# =============================================================================
def c_atom(a):
    if isinstance(a, str): return a
    if a[0] == 'i': return f'PN_INT({a[1]}LL)'
    if a[0] == 'f': return f'PN_FLT_BITS(0x{a[1]:08x}u)'
    return 'PN_UNIT' if a[0] == 'unit' else 'PN_NIL'


class Emitter:
    def __init__(self, fns, table, parallel):
        self.fns, self.table, self.parallel, self.out = fns, table, parallel, []

    def run(self, rt_src, main_name):
        o = self.out
        o.append('/* generated by pipec (Pipeline Notation v3.1) */')
        if self.parallel: o.append('#define PN_DEFAULT_THREADS -1')
        o.append(rt_src)
        for f in self.fns: o.append(f'static V {f.name}({", ".join("V " + p for p in f.params)});')
        for i, (fname, ui, ne) in enumerate(self.table):          # closure entry points: captured fields -> params
            args = (['c[0]'] + [f'c[{j + 1}]' for j in range(ne)]) if ui else (['PN_UNIT'] + [f'c[{j}]' for j in range(ne)])
            o.append(f'static V boxtab_{i}(V *c) {{ return {fname}({", ".join(args)}); }}')
        o.append('V (*const pn_fn_table[])(V *) = { ' + ', '.join([f'boxtab_{i}' for i in range(len(self.table))] + ['0']) + ' };')
        for f in self.fns:
            o.append(f'static V {f.name}({", ".join("V " + p for p in f.params)}) {{')
            body = []
            jumps = self.block(f.blk, 1, body, f, None)
            if jumps: o.append('top:;')
            o += body
            o.append('}')
        o.append(f'int main(void) {{ return pn_run({main_name}); }}')
        return '\n'.join(o) + '\n'

    def block(self, blk, ind, out, fn, yv):
        pad, jumps = '  ' * ind, False
        for s in blk.stmts:
            if isinstance(s, Let): out.append(pad + self.let(s))
            elif isinstance(s, Drop): out.append(pad + f'pn_drop({s.v});')
            elif isinstance(s, DropTok): out.append(pad + f'pn_drop_tok({s.v});')
            elif isinstance(s, Dup): out.append(pad + f'pn_dup({s.v});')
            elif isinstance(s, Unpack):
                u, w = s.tk + '_u', len(s.ys)
                out.append(pad + f'V {u}[{w}]; Cell *{s.tk}; pn_unpack({c_atom(s.a)}, {u}, {w}, &{s.tk});')
                for i, y in enumerate(s.ys): out.append(pad + f'V {y} = {u}[{i}];')
            elif isinstance(s, Case): jumps |= self.case(s, ind, out, fn)
        t = blk.term
        if t:
            k, atoms = t
            if k == 'ret': out.append(pad + f'return {c_atom(atoms[0])};')
            elif k == 'yield': out.append(pad + f'{yv} = {c_atom(atoms[0])};')
            elif k == 'jump':
                moves = [(p, c_atom(a)) for p, a in zip(fn.params, atoms) if c_atom(a) != p]
                tmp = ' '.join(f'V _n{i} = {a};' for i, (_, a) in enumerate(moves))
                asg = ' '.join(f'{p} = _n{i};' for i, (p, _) in enumerate(moves))
                out.append(pad + f'{{ {tmp} {asg} goto top; }}'); jumps = True
        return jumps

    def case(self, s, ind, out, fn):
        pad, a = '  ' * ind, [c_atom(x) for x in s.args]
        if s.y: out.append(pad + f'V {s.y};')
        (b0, arm0), (b1, arm1) = s.arms
        pre0 = pre1 = None
        if s.op == 'test':
            cond = f'pn_truthy({a[0]})'
        elif s.op == 'sense_cons':
            cond = f'{a[0]} != PN_NIL'
            if b0: pre0 = f'V {b0} = {a[0]};'
        elif s.op == 'sense_nil':
            cond = f'{a[0]} == PN_NIL'
            if b1: pre1 = f'V {b1} = {a[0]};'
        else:
            sv = f'sv_{s.y or id(s)}'
            out.append(pad + f'PnS {sv} = pn_unbox({a[0]});')
            cond = f'{sv}.tag == 0'
            if b0: pre0 = f'V {b0} = {sv}.v;'
            if b1: pre1 = f'V {b1} = {sv}.v;'
        out.append(pad + f'if ({cond}) {{')
        if pre0: out.append(pad + '  ' + pre0)
        j = self.block(arm0, ind + 1, out, fn, s.y)
        out.append(pad + '} else {')
        if pre1: out.append(pad + '  ' + pre1)
        j |= self.block(arm1, ind + 1, out, fn, s.y)
        out.append(pad + '}')
        return j

    def let(self, s):
        a = [c_atom(x) for x in s.args]
        tok = s.reuse or 'NULL'
        op, y = s.op[0], s.y
        if op == 'mktup':
            if len(a) == 2: return f'V {y} = pn_tup2({tok}, {a[0]}, {a[1]});'
            return f'V {y} = pn_tupn({tok}, {len(a)}, (V[]){{{", ".join(a)}}});'
        if op == 'mkcons': return f'V {y} = pn_cons({tok}, {a[0]}, {a[1]});'
        if op == 'tocons': return f'V {y} = pn_tocons({a[0]});'
        if op == 'mkinj': return f'V {y} = pn_inj({tok}, {s.op[1]}, {a[0]});'
        if op == 'mksense_cons': return f'V {y} = pn_mksense_cons({tok}, {a[0]});'
        if op == 'mksense_nil': return f'V {y} = pn_mksense_nil({tok}, {a[0]});'
        if op == 'mksense_test': return f'V {y} = pn_mksense_test({tok}, {a[0]}, {a[1]});'
        if op == 'mkbox':
            caps = f'(V[]){{{", ".join(a)}}}' if a else 'NULL'
            return f'V {y} = pn_boxn({tok}, {s.op[1]}, {s.op[2]}, {caps});'
        if op == 'proj': return f'V {y} = pn_proj({a[0]}, {s.op[1]});'
        if op == 'call': return f'V {y} = {s.op[1]}({", ".join(a)});'
        if op == 'force': return f'V {y} = pn_force({a[0]});'
        if op == 'prim': return f'V {y} = {PRIM_C[s.op[1]]}({a[0]}, {a[1]});'
        if op == 'prim1': return f'V {y} = {PRIM1_C[s.op[1]]}({a[0]});'
        if op == 'spawn': return f'PnTask {y}; pn_spawn(&{y}, {s.op[1]}, {a[0]});'
        if op == 'join': return f'V {y} = pn_join(&{a[0]});'
        raise PipeError(f'internal: emit {op}')


# =============================================================================
# 6. Dump + driver
# =============================================================================
def dump_block(blk, ind, out):
    pad = '  ' * ind
    for s in blk.stmts:
        if isinstance(s, Let):
            r = f'  [reuse {s.reuse}]' if s.reuse else ''
            out.append(f'{pad}{s.y} = {s.op[0]}{"".join(":" + str(x) for x in s.op[1:])}({", ".join(map(str, s.args))}){r}')
        elif isinstance(s, Unpack): out.append(f'{pad}({", ".join(s.ys)}, {s.tk}) = unpack({s.a})')
        elif isinstance(s, Drop): out.append(f'{pad}drop {s.v}')
        elif isinstance(s, DropTok): out.append(f'{pad}drop-reuse-token {s.v}')
        elif isinstance(s, Dup): out.append(f'{pad}dup {s.v}')
        elif isinstance(s, Case):
            out.append(f'{pad}{s.y or "·"} = case {s.op}({", ".join(map(str, s.args))}):')
            for i, (b, arm) in enumerate(s.arms):
                out.append(f'{pad}  | {"up" if i == 0 else "down"}({b or ""}) ->')
                dump_block(arm, ind + 2, out)
    out.append(f'{pad}{blk.term[0] + " " + ", ".join(map(str, blk.term[1])) if blk.term else "(all arms return)"}')


def compile_source(src, parallel=False, typecheck=True, dump=None, types_out=None):
    core, sigs, types = parse_all(src)
    live, stack = set(), ['main']                 # keep only what main reaches
    while stack:
        n = stack.pop()
        if n in live: continue
        live.add(n)
        r = set(); refs(core[n], r); stack += list(r)
    core = {n: c for n, c in core.items() if n in live}
    if dump == 'core':
        return '\n'.join(f'{n} := {c}' for n, c in core.items())
    if typecheck:
        from pipetypes import check_program
        tys = check_program(core, {n: s for n, s in sigs.items() if n in live}, types)
        if types_out is not None: types_out.update(tys)
    lw = Lowerer(parallel)
    for n, c in core.items():
        lw.lift(c, 'def', Env({}), mangle(n))
    out = []
    for fn in lw.fns:
        scalarize(fn, lw.scalar)
        assign_reuse(fn.blk, [])
        li = perceus_block(fn.blk, set(), lw.scalar)
        for p in fn.params:
            if p not in li: fn.blk.stmts.insert(0, Drop(p))
        if dump == 'ir':
            out.append(f'fn {fn.name}({", ".join(fn.params)}):'); dump_block(fn.blk, 1, out); out.append('')
    if dump == 'ir': return '\n'.join(out)
    rt = open(os.path.join(HERE, 'pn_rt.h')).read()
    return Emitter(lw.fns, lw.table, parallel).run(rt, mangle('main'))


def main():
    ap = argparse.ArgumentParser(description='Pipeline Notation v3.1 -> C11 compiler')
    ap.add_argument('src'); ap.add_argument('-o', '--output')
    ap.add_argument('--run', action='store_true', help='compile with $CC and run')
    ap.add_argument('--parallel', action='store_true', help='offload heavy bundle lanes to the worker pool')
    ap.add_argument('--no-typecheck', action='store_true')
    ap.add_argument('--types', action='store_true', help='print inferred types')
    ap.add_argument('--dump-core', action='store_true'); ap.add_argument('--dump-ir', action='store_true')
    ap.add_argument('--cc', default=os.environ.get('CC', 'gcc')); ap.add_argument('-O', default='-O2')
    a = ap.parse_args()
    src = open(a.src).read()
    try:
        types = {}
        dump = 'core' if a.dump_core else 'ir' if a.dump_ir else None
        res = compile_source(src, a.parallel, not a.no_typecheck, dump, types)
    except PipeError as e:
        print(f'{a.src}:{e}', file=sys.stderr); sys.exit(1)
    if a.types:
        for n, t in types.items():
            if not n.startswith('pn'): print(f'{n} : {t}')
        if not (a.run or a.output or dump): return
    if dump: print(res); return
    cfile = a.output or (os.path.splitext(a.src)[0] + '.c')
    open(cfile, 'w').write(res)
    if a.run:
        exe = os.path.splitext(cfile)[0] + '.bin'
        subprocess.check_call([a.cc, a.O, '-std=gnu11', '-pthread', '-w', cfile, '-o', exe, '-lm'])
        sys.exit(subprocess.call([exe]))
    print(f'wrote {cfile}', file=sys.stderr)


if __name__ == '__main__':
    main()
