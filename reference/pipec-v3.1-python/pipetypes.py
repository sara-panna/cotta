"""pipetypes -- type inference / checking for Pipeline Notation Core IR.

  * Hindley-Milner, top-level definitions are let-polymorphic; `name := ...` may call itself (monomorphic
    inside its own body unless a signature is given); `rec` bodies are monomorphic
  * signatures `f : A => B;` are checked (rigid type variables) and make mutual recursion possible
  * bundles are tuple rows  (a | b | ..rho)  with optional lane labels (x: a | y: b), so  #i  and  u.field
    need no annotation and widths are checked at unification time
  * distributive law at the type level   (X | A +| B)  ==>  (X | A) +| (X | B)
  * `type T A := ...;` aliases; recursive aliases must be guarded by a box [ ... ] and are unified
    coinductively (Stream A := [ () => (A | Stream A) ])
"""
from pipeparse import PipeError, refs, pat_names


class TypeErr(Exception):
    pass


class TVar:
    __slots__ = ('ref', 'id')
    _n = 0
    def __init__(self):
        TVar._n += 1; self.id = TVar._n; self.ref = None


class TCon:
    __slots__ = ('name', 'args')
    def __init__(self, name, args=()): self.name, self.args = name, list(args)


class TProd:
    __slots__ = ('items', 'tail', 'labels')
    def __init__(self, items, tail=None, labels=None):
        self.items, self.tail = list(items), tail
        self.labels = list(labels) if labels else [None] * len(self.items)


INT, FLOAT, BOOL, UNIT = TCon('Int'), TCon('Float'), TCon('Bool'), TCon('Unit')
def List(a): return TCon('List', [a])
def Sum(a, b): return TCon('Sum', [a, b])
def Box(a, b): return TCon('Box', [a, b])
def Fn(a, b): return TCon('Fn', [a, b])


def prune(t):
    while isinstance(t, TVar) and t.ref is not None: t = t.ref
    return t


ALIASES = {}          # name -> (params, ast, guarded)


def flat(p):
    items, labels, tail = list(p.items), list(p.labels), p.tail
    while tail is not None:
        tail = prune(tail)
        if isinstance(tail, TProd): items += tail.items; labels += tail.labels; tail = tail.tail
        elif isinstance(tail, TVar): break
        else: raise TypeErr('malformed bundle row')
    return items, labels, tail


# ---- type ASTs -> types -------------------------------------------------------
def type_from_ast(a, tv, strict):
    k = a[0]
    r = lambda x: type_from_ast(x, tv, strict)
    if k == 'tunit': return UNIT
    if k == 'tlist': return List(r(a[1]))
    if k == 'tsum': return Sum(r(a[1]), r(a[2]))
    if k == 'tfn': return Fn(r(a[1]), r(a[2]))
    if k == 'tbox':
        inner = a[1]
        if inner[0] == 'tfn': return Box(r(inner[1]), r(inner[2]))
        return Box(UNIT, r(inner))
    if k == 'tprod':
        return TProd([r(t) for _, t in a[1]], None, [lb for lb, _ in a[1]])
    if k == 'tname':
        name, args = a[1], a[2]
        if name in ('Int', 'Float', 'Bool') and not args: return {'Int': INT, 'Float': FLOAT, 'Bool': BOOL}[name]
        if name in ALIASES:
            params = ALIASES[name][0]
            if len(args) != len(params):
                raise TypeErr(f"type '{name}' takes {len(params)} argument(s), got {len(args)}")
            return TCon(name, [r(x) for x in args])
        if args: raise TypeErr(f"unknown type constructor '{name}'")
        if name not in tv:
            if strict: raise TypeErr(f"unbound type variable '{name}'")
            tv[name] = TVar()
        return tv[name]
    raise TypeErr(f'bad type {k}')


def is_alias(t): return isinstance(t, TCon) and t.name in ALIASES


def expand(t):
    params, ast, _ = ALIASES[t.name]
    return type_from_ast(ast, dict(zip(params, t.args)), True)


# ---- printing -------------------------------------------------------------------
def show(t, names=None, stack=None):
    names = {} if names is None else names
    stack = [] if stack is None else stack
    t = prune(t)
    if isinstance(t, TVar):
        return names.setdefault(t.id, "'" + chr(97 + len(names) % 26) + (str(len(names) // 26) if len(names) >= 26 else ''))
    if id(t) in stack: return '…'
    stack = stack + [id(t)]
    S = lambda x: show(x, names, stack)
    if isinstance(t, TProd):
        items, labels, tail = flat(t)
        parts = [(f'{lb}: ' if lb else '') + S(i) for i, lb in zip(items, labels)]
        return '(' + ' | '.join(parts + (['..'] if tail is not None else [])) + ')'
    if t.name == 'List':
        s = S(t.args[0]); inner = prune(t.args[0])
        return f'({s})*' if isinstance(inner, TCon) and inner.name in ('Sum', 'Fn') else s + '*'
    if t.name == 'Sum': return f'{S(t.args[0])} +| {S(t.args[1])}'
    if t.name == 'Box': return f'[ {S(t.args[0])} => {S(t.args[1])} ]'
    if t.name == 'Fn': return f'{S(t.args[0])} => {S(t.args[1])}'
    if t.args:
        def atom(x):
            s = S(x); px = prune(x)
            return f'({s})' if isinstance(px, TCon) and (px.args or px.name in ('List', 'Sum')) else s
        return t.name + ' ' + ' '.join(atom(x) for x in t.args)
    return t.name


# ---- unification (coinductive on regular trees) -------------------------------------
def occurs_unguarded(v, t, seen):
    t = prune(t)
    if t is v: return True
    if id(t) in seen: return False
    seen.add(id(t))
    if isinstance(t, TCon):
        if t.name == 'Box': return False
        if is_alias(t):
            if ALIASES[t.name][2]: return False
            return occurs_unguarded(v, expand(t), seen)
        return any(occurs_unguarded(v, a, seen) for a in t.args)
    if isinstance(t, TProd):
        return any(occurs_unguarded(v, i, seen) for i in t.items) or \
               (t.tail is not None and occurs_unguarded(v, t.tail, seen))
    return False


def bind(v, t):
    if occurs_unguarded(v, t, set()):
        raise TypeErr('infinite type: a recursive type must be guarded by a box [ ... ]'
                      ' (e.g. a loop that forgot to swap/advance its state)')
    v.ref = t


def distribute(p):
    """(X | A +| B | ..)  ->  (X | A | ..) +| (X | B | ..)   or None"""
    items, labels, tail = flat(p)
    for j, it in enumerate(items):
        it = prune(it)
        if isinstance(it, TCon) and it.name == 'Sum':
            mk = lambda x: TProd(items[:j] + [x] + items[j + 1:], tail, labels)
            return Sum(mk(it.args[0]), mk(it.args[1]))
    return None


def akey(t):
    return ('al', t.name, tuple(id(prune(x)) for x in t.args)) if is_alias(t) else id(t)


def unify(a, b, seen=None):
    seen = set() if seen is None else seen
    a, b = prune(a), prune(b)
    if a is b: return
    if isinstance(a, TVar): return bind(a, b)
    if isinstance(b, TVar): return bind(b, a)
    if is_alias(a) or is_alias(b):
        key = (akey(a), akey(b))
        if key in seen: return
        seen.add(key)
        if is_alias(a) and is_alias(b) and a.name == b.name:
            for x, y in zip(a.args, b.args): unify(x, y, seen)
            return
        return unify(expand(a) if is_alias(a) else a, expand(b) if is_alias(b) else b, seen)
    key = (id(a), id(b))
    if key in seen: return
    seen.add(key)
    if isinstance(a, TProd) and isinstance(b, TProd):
        ia, la, ta = flat(a); ib, lb, tb = flat(b)
        n = min(len(ia), len(ib))
        for i in range(n):
            unify(ia[i], ib[i], seen)
            if la[i] and lb[i] and la[i] != lb[i]:
                raise TypeErr(f"bundle lane label mismatch: '{la[i]}' vs '{lb[i]}'")
        for node, other in ((a, lb), (b, la)):          # propagate labels onto unlabeled nodes
            for i in range(min(len(node.items), n)):
                if node.labels[i] is None and other[i]: node.labels[i] = other[i]
        ra, rb = ia[n:], ib[n:]
        if ra:
            if tb is None: raise TypeErr(f'bundle width mismatch: {show(a)} vs {show(b)}')
            bind(tb, TProd(ra, ta, la[n:]))
        elif rb:
            if ta is None: raise TypeErr(f'bundle width mismatch: {show(a)} vs {show(b)}')
            bind(ta, TProd(rb, tb, lb[n:]))
        elif ta is None and tb is None: pass
        elif ta is None: tb.ref = TProd([], None)
        elif tb is None: ta.ref = TProd([], None)
        else: unify(ta, tb, seen)
        return
    if isinstance(a, TProd) and isinstance(b, TCon) and b.name == 'Sum':
        d = distribute(a)
        if d is not None: return unify(d, b, seen)
    if isinstance(b, TProd) and isinstance(a, TCon) and a.name == 'Sum':
        return unify(b, a, seen)
    if isinstance(a, TCon) and isinstance(b, TCon) and a.name == b.name and len(a.args) == len(b.args):
        for x, y in zip(a.args, b.args): unify(x, y, seen)
        return
    names = {}
    raise TypeErr(f'cannot unify {show(a, names)} with {show(b, names)}')


def instantiate(t, memo=None):
    memo = {} if memo is None else memo
    t = prune(t)
    if id(t) in memo: return memo[id(t)]
    if isinstance(t, TVar):
        memo[id(t)] = TVar(); return memo[id(t)]
    if isinstance(t, TCon):
        n = TCon(t.name); memo[id(t)] = n
        n.args = [instantiate(a, memo) for a in t.args]; return n
    n = TProd([]); memo[id(t)] = n
    n.items = [instantiate(i, memo) for i in t.items]
    n.labels = list(t.labels)
    n.tail = None if t.tail is None else instantiate(t.tail, memo)
    return n


# ---- inference over Core --------------------------------------------------------------
class Ctx:
    def __init__(self, schemes, mono):
        self.schemes, self.mono, self.recs, self.env, self.pending = schemes, mono, [], {}, []


INT_OPS = {'+', '-', '*', '/', '%', '>>', '<<'}
INT_CMP = {'<', '>', '<=', '>=', '==', '!='}
FLT_OPS = {'+.', '-.', '*.', '/.', '^'}
FLT_CMP = {'<.', '>.', '=.'}
BOOL_OPS = {'&&', '||'}
PRIM1 = {'sqrt': (FLOAT, FLOAT), 'floatToBits': (FLOAT, INT), 'bitsToFloat': (INT, FLOAT)}


def pat_type(p, env):
    k = p[0]
    if k == 'pid': t = TVar(); env[p[1]] = t; return t
    if k == 'phole': return TVar()
    if k == 'punit': return UNIT
    return TProd([pat_type(q, env) for q in p[1]])


def lbl_env(env, stage, out):
    env = dict(env)
    out = prune(out)
    for lab, ty in zip(stage[1], out.items):
        if lab is not None: env[lab] = ty
    return env


def infer(t, c):
    k = t[0]
    if k == 'id': a = TVar(); return a, a
    if k == 'const': return TVar(), INT
    if k == 'flt': return TVar(), FLOAT
    if k == 'str': return TVar(), List(INT)
    if k == 'unit': return TVar(), UNIT
    if k == 'nil': return TVar(), List(TVar())
    if k == 'proj':
        items = [TVar() for _ in range(t[1] + 1)]
        return TProd(items, TVar()), items[t[1]]
    if k == 'var':
        if t[1] not in c.env: raise TypeErr(f"unbound variable '{t[1]}'")
        return TVar(), c.env[t[1]]
    if k == 'field':
        a, bt = infer(t[1], c); r = TVar()
        c.pending.append((bt, t[2], r, t[3]))
        return a, r
    if k == 'lam':
        env0 = c.env; c.env = dict(env0)
        try:
            pt = pat_type(t[1], c.env)
            a, b = infer(t[2], c)
        finally:
            c.env = env0
        unify(a, pt)
        return pt, b
    if k == 'seq':
        env0 = c.env
        try:
            a0, b = infer(t[1][0], c)
            if t[1][0][0] == 'lbl': c.env = lbl_env(c.env, t[1][0], b)
            for s in t[1][1:]:
                a1, b1 = infer(s, c)
                unify(b, a1); b = b1
                if s[0] == 'lbl': c.env = lbl_env(c.env, s, b)
        finally:
            c.env = env0
        return a0, b
    if k in ('par', 'lbl'):
        a, outs = TVar(), []
        lanes = t[1] if k == 'par' else t[2]
        for l in lanes:
            la, lb = infer(l, c); unify(a, la); outs.append(lb)
        if k == 'lbl':
            for o in outs:
                o = prune(o)
                if isinstance(o, TCon) and o.name == 'Sum':
                    raise TypeErr('a labeled bundle cannot contain a sensor lane')
            return a, TProd(outs, None, t[1])
        d = distribute(TProd(outs))
        return a, (d if d is not None else TProd(outs))
    if k == 'br':
        au, ru = infer(t[1], c); ad, rd = infer(t[2], c)
        unify(ru, rd)
        return Sum(au, ad), ru
    if k == 'prim':
        o = t[1]
        if o in INT_OPS: return TProd([INT, INT]), INT
        if o in INT_CMP: return TProd([INT, INT]), BOOL
        if o in FLT_OPS: return TProd([FLOAT, FLOAT]), FLOAT
        if o in FLT_CMP: return TProd([FLOAT, FLOAT]), BOOL
        if o in BOOL_OPS: return TProd([BOOL, BOOL]), BOOL
        raise TypeErr(f'unknown operator {o}')
    if k == 'prim1': return PRIM1[t[1]]
    if k == 'cons':
        a = TVar(); return TProd([a, List(a)]), List(a)
    if k == 'mklist':
        a = TVar()
        return (a if t[1] == 1 else TProd([a] * t[1])), List(a)
    if k == 'sense':
        a = TVar(); pair = TProd([a, List(a)])
        return List(a), (Sum(pair, UNIT) if t[1] == 'cons' else Sum(UNIT, pair))
    if k == 'pred':
        a, r = infer(t[1], c); unify(r, BOOL)
        return a, Sum(a, a)
    if k == 'box':
        a, b = infer(t[1], c); return a, Box(a, b)
    if k == 'force':
        a, b = TVar(), TVar(); return Box(a, b), b
    if k == 'rec':
        a, r = TVar(), TVar(); c.recs.append((a, r))
        try:
            ba, bb = infer(t[1], c)
        finally:
            c.recs.pop()
        unify(ba, a); unify(bb, r)
        return a, r
    if k == 'recall':
        if not c.recs: raise TypeErr("'rec' outside of a rec body")
        return c.recs[-1]
    if k == 'call':
        fn = c.mono[t[1]] if t[1] in c.mono else instantiate(c.schemes[t[1]])
        return fn.args[0], fn.args[1]
    raise TypeErr(f'unknown core node {k}')


def mentions(ast, name):
    if isinstance(ast, tuple):
        if ast and ast[0] == 'tname' and ast[1] == name: return True
        return any(mentions(x, name) for x in ast[1:])
    if isinstance(ast, list): return any(mentions(x, name) for x in ast)
    return False


def check_program(core, sigs=None, types=None):
    sigs, types = sigs or {}, types or {}
    ALIASES.clear()
    ALIASES['String'] = ([], ('tlist', ('tname', 'Int', [], None)), False)
    try:
        for name, (params, ast) in types.items():
            guarded = ast[0] == 'tbox'
            if not guarded and mentions(ast, name):
                raise TypeErr(f"type '{name}' refers to itself; a recursive type must be guarded by a box [ ... ]")
            ALIASES[name] = (params, ast, guarded)
        schemes = {n: (lambda ty: ty if ty.name == 'Fn' else Fn(TVar(), ty))(type_from_ast(a, {}, False))
                   for n, a in sigs.items()}
    except TypeErr as e:
        raise PipeError(f'0:0: type error in a declaration: {e}')
    order, state = [], {}

    def visit(n):
        if state.get(n) == 2: return
        state[n] = 1
        r = set(); refs(core[n], r)
        for m in sorted(r):
            if m == n or m in schemes: continue
            if state.get(m) == 1:
                raise PipeError(f"0:0: '{n}' and '{m}' are mutually recursive; add a type signature to one of them "
                                f"(or use rec ( ... ))")
            visit(m)
        state[n] = 2; order.append(n)
    for n in core: visit(n)
    done = {}
    for n in order:
        ctx = Ctx(schemes, {})
        try:
            if n not in sigs: ctx.mono[n] = Fn(TVar(), TVar())
            a, b = infer(core[n], ctx)
            fn = Fn(a, b)
            if n in ctx.mono: unify(ctx.mono[n], fn)
            if n in sigs:
                memo = {}
                inst = instantiate(schemes[n], memo)
                rigid = [v for v in memo.values() if isinstance(v, TVar)]
                unify(fn, inst)
                seen = set()
                for v in rigid:
                    p = prune(v)
                    if not isinstance(p, TVar) or id(p) in seen:
                        raise TypeErr(f'the definition is less general than its signature  {show(schemes[n])}')
                    seen.add(id(p))
            for bt, label, r, cell in ctx.pending:
                p = prune(bt)
                if not isinstance(p, TProd):
                    raise TypeErr(f"cannot resolve field '.{label}': the value is not known to be a labeled "
                                  f"bundle here (add a type signature)")
                items, labels, _ = flat(p)
                if label not in labels: raise TypeErr(f"no field '{label}' in {show(p)}")
                idx = labels.index(label)
                unify(items[idx], r); cell[0] = idx
        except TypeErr as e:
            raise PipeError(f"0:0: type error in '{n}': {e}")
        if n not in sigs: schemes[n] = fn
        done[n] = show(schemes[n])
    return done
