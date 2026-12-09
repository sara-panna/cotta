"""pipeparse -- Pipeline Notation v3.1 front end (lexer, parser, desugarer).

Implements docs/SPEC_v3.1 (syntax & grammar).  Extensions kept from earlier pipec versions
are marked [ext]:   `(!)` force a box,  `f^` iterate (postfix, no space),  `%` modulo.
"""
import re, struct
from collections import namedtuple


class PipeError(Exception):
    pass


# =============================================================================
# 1. Lexer
# =============================================================================
KEYWORDS = {'type', 'fn', 'rec', 'else'}
Tok = namedtuple('Tok', 'kind text val space after line col')

OPSEC_OPS = sorted(['+.', '-.', '*.', '/.', '<.', '>.', '=.', '<=', '>=', '==', '!=', '&&', '||', '>>', '<<',
                    '++', '+', '-', '*', '/', ':', '<', '>', '=', '%'], key=len, reverse=True)
OPSEC_RE = re.compile(r'\((' + '|'.join(re.escape(o) for o in OPSEC_OPS) + r')\)')
HEX_RE, FLT_RE, INT_RE = re.compile(r'-?0[xX][0-9a-fA-F]+'), re.compile(r'-?\d+\.\d+F?'), re.compile(r'-?\d+')
HOLELIST_RE = re.compile(r'<_*>')
MULTI = [':=', '->', '=>', '+|', '+.', '-.', '*.', '/.', '<.', '>.', '=.', '<=', '>=', '==', '!=',
         '&&', '||', '>>', '<<', '++']
SINGLE = set('(){}[]|;:.~?*/\\^+-%<>=!')

# precedence: higher binds tighter.  (level, assoc)   -- spec section 4
PREC = {'^': (4, 'r'),
        '*': (5, 'l'), '/': (5, 'l'), '*.': (5, 'l'), '/.': (5, 'l'), '>>': (5, 'l'), '<<': (5, 'l'), '%': (5, 'l'),
        '+': (6, 'l'), '-': (6, 'l'), '+.': (6, 'l'), '-.': (6, 'l'),
        '<': (7, 'n'), '>': (7, 'n'), '=': (7, 'n'), '<.': (7, 'n'), '>.': (7, 'n'), '=.': (7, 'n'),
        '<=': (7, 'n'), '>=': (7, 'n'), '==': (7, 'n'), '!=': (7, 'n'),
        '&&': (8, 'l'), '||': (8, 'l')}


def f32_bits(x):
    return struct.unpack('<I', struct.pack('<f', x))[0]


def lex(src):
    toks, i, n, line, ls, space = [], 0, len(src), 1, 0, True

    def err(msg, at=None):
        raise PipeError(f'{line}:{(i if at is None else at) - ls + 1}: {msg}')

    def push(kind, text, val, j):
        nonlocal i, space
        after = j >= n or src[j] in ' \t\r\n'
        toks.append(Tok(kind, text, val, space, after, line, i - ls + 1))
        i, space = j, False

    while i < n:
        c = src[i]
        if c in ' \t\r':
            i += 1; space = True; continue
        if c == '\n':
            i += 1; line += 1; ls = i; space = True; continue
        if c == '(':
            m = OPSEC_RE.match(src, i)
            if m: push('opsec', m.group(1), None, m.end()); continue
            if src.startswith('(!)', i): push('force', '(!)', None, i + 3); continue
            if src.startswith('()', i): push('unit', '()', None, i + 2); continue
            if src.startswith('(*', i):                       # (* nested comment *)
                depth, j = 1, i + 2
                while j < n and depth:
                    if src.startswith('(*', j): depth += 1; j += 2
                    elif src.startswith('*)', j): depth -= 1; j += 2
                    else:
                        if src[j] == '\n': line += 1; ls = j + 1
                        j += 1
                if depth: err('unterminated comment')
                i, space = j, True; continue
        if c == '<':
            m = HOLELIST_RE.match(src, i)
            if m: push('holelist', m.group(), len(m.group()) - 2, m.end()); continue
        if c.isdigit() or (c == '-' and i + 1 < n and src[i + 1].isdigit()):
            m = HEX_RE.match(src, i)
            if m: push('int', m.group(), int(m.group(), 16), m.end()); continue
            m = FLT_RE.match(src, i)
            if m: push('flt', m.group(), f32_bits(float(m.group().rstrip('F'))), m.end()); continue
            m = INT_RE.match(src, i)
            push('int', m.group(), int(m.group()), m.end()); continue
        if c == '"':
            j, out = i + 1, []
            while j < n and src[j] != '"':
                if src[j] == '\\' and j + 1 < n:
                    out.append({'n': '\n', 't': '\t', '"': '"', '\\': '\\'}.get(src[j + 1], src[j + 1])); j += 2
                else:
                    out.append(src[j]); j += 1
            if j >= n: err('unterminated string literal')
            push('str', src[i:j + 1], ''.join(out), j + 1); continue
        if c == '#':
            j = i + 1
            while j < n and src[j].isdigit(): j += 1
            if j == i + 1: err("'#' must be followed by an index (#0, #1, ...)")
            push('proj', src[i:j], int(src[i + 1:j]), j); continue
        if c.isalpha() or c == '_':
            j = i + 1
            while j < n and (src[j].isalnum() or src[j] in "_'"): j += 1
            w = src[i:j]
            push('hole' if w == '_' else 'kw' if w in KEYWORDS else 'id', w, None, j); continue
        for m in MULTI:
            if src.startswith(m, i): push('op', m, None, i + len(m)); break
        else:
            if c in SINGLE: push('op', c, None, i + 1)
            else: err(f'unexpected character {c!r}')
    toks.append(Tok('eof', '', None, True, True, line, i - ls + 1))
    return toks


# =============================================================================
# 2. Parser (spec section 3)  ->  surface AST (tuples)
# =============================================================================
class Parser:
    def __init__(self, toks):
        self.t, self.i = toks, 0

    def peek(self, k=0): return self.t[min(self.i + k, len(self.t) - 1)]
    def next(self): tk = self.peek(); self.i += 1; return tk

    def err(self, tk, msg):
        raise PipeError(f'{tk.line}:{tk.col}: {msg}')

    def at(self, text, k=0):
        t = self.peek(k); return t.kind == 'op' and t.text == text

    def accept(self, text):
        if self.at(text): self.i += 1; return True
        return False

    def expect(self, text):
        tk = self.next()
        if not (tk.kind == 'op' and tk.text == text):
            hint = ''
            if tk.kind == 'op' and tk.text in PREC:
                hint = '  (infix operators need a space on both sides: a + b)'
            self.err(tk, f"expected '{text}' but found '{tk.text or 'end of input'}'{hint}")

    # ---- declarations ---------------------------------------------------------
    def program(self):
        decls = []
        while self.peek().kind != 'eof':
            t = self.peek()
            if t.kind == 'kw' and t.text == 'type':
                self.next(); name = self.next()
                if name.kind != 'id': self.err(name, 'expected a type name')
                params = []
                while self.peek().kind == 'id': params.append(self.next().text)
                self.expect(':='); ty = self.typeexpr(); self.expect(';')
                decls.append(('type', name.text, params, ty, name))
            elif t.kind == 'id' and self.at(':=', 1):
                self.next(); self.next()
                body = self.pipe(); self.expect(';')
                decls.append(('def', t.text, body, t))
            elif t.kind == 'id' and self.at(':', 1):
                self.next(); self.next()
                ty = self.typeexpr(); self.expect(';')
                decls.append(('sig', t.text, ty, t))
            else:
                self.err(t, "expected a declaration:  name := expr;   name : type;   type T := ...;")
        return decls

    # ---- types ------------------------------------------------------------------
    def typeexpr(self):
        a = self.typesum()
        if self.accept('=>'): return ('tfn', a, self.typeexpr())
        return a

    def typesum(self):
        items = [self.typepostfix()]
        while self.accept('+|'): items.append(self.typepostfix())
        r = items[-1]
        for x in reversed(items[:-1]): r = ('tsum', x, r)
        return r

    def typepostfix(self):
        t = self.typeprimary()
        while self.at('*'): self.next(); t = ('tlist', t)
        return t

    def starts_type(self):
        t = self.peek()
        return t.kind in ('unit', 'id') or (t.kind == 'op' and t.text in ('(', '['))

    def typeprimary(self):
        t = self.next()
        if t.kind == 'unit': return ('tunit',)
        if t.kind == 'id':
            args = []
            while self.starts_type(): args.append(self.typeprimary())
            return ('tname', t.text, args, t)
        if t.kind == 'op' and t.text == '(':
            lanes = []
            while True:
                label = None
                if self.peek().kind == 'id' and self.at(':', 1): label = self.next().text; self.next()
                lanes.append((label, self.typeexpr()))
                if not self.accept('|'): break
            self.expect(')')
            if len(lanes) == 1 and lanes[0][0] is None: return lanes[0][1]
            return ('tprod', lanes)
        if t.kind == 'op' and t.text == '[':
            ty = self.typeexpr(); self.expect(']')
            return ('tbox', ty)
        self.err(t, f"unexpected '{t.text}' in a type")

    # ---- expressions --------------------------------------------------------------
    def pipe(self):
        stages = [self.infix(0)]
        while self.at('->'):
            self.next(); stages.append(self.infix(0))
        return ('seq', stages) if len(stages) > 1 else stages[0]

    def is_infix(self, t):
        return t.kind == 'op' and t.text in PREC and t.space and t.after

    def infix(self, minp):
        lhs = self.postfix()
        while True:
            t = self.peek()
            if not self.is_infix(t): break
            p, assoc = 10 - PREC[t.text][0], PREC[t.text][1]      # spec level 1 = tightest -> larger = tighter here
            if p < minp: break
            self.next()
            rhs = self.infix(p if assoc == 'r' else p + 1)
            lhs = ('infix', t.text, lhs, rhs)
            t2 = self.peek()
            if assoc == 'n' and self.is_infix(t2) and 10 - PREC[t2.text][0] == p:
                self.err(t2, 'comparison operators do not chain; add parentheses')
        return lhs

    def postfix(self):
        e = self.app()
        while True:
            t = self.peek()
            if t.kind != 'op' or t.space or t.text not in ('*', '~', '/', '\\', '?', '^'): break
            self.next(); e = ('post', t.text, e)
        return e

    def starts_primary(self):
        t = self.peek()
        if t.kind in ('int', 'flt', 'str', 'id', 'hole', 'proj', 'unit', 'opsec', 'force', 'holelist'): return True
        if t.kind == 'kw': return t.text in ('fn', 'rec')
        if t.kind == 'op':
            if t.text in ('(', '{', '['): return True
            if t.text == '<': return not self.is_infix(t)
        return False

    def app(self):
        f = self.primary()
        args = []
        while self.starts_primary(): args.append(self.primary())
        return ('app', f, args, self.t[self.i - 1]) if args else f

    def pattern(self):
        t = self.next()
        if t.kind == 'unit': return ('punit',)
        if t.kind == 'hole': return ('phole',)
        if t.kind == 'id': return ('pid', t.text)
        if t.kind == 'op' and t.text == '(':
            ps = [self.pattern()]
            while self.accept('|'): ps.append(self.pattern())
            self.expect(')')
            return ps[0] if len(ps) == 1 else ('ptup', ps)
        self.err(t, 'expected a pattern: x   _   ()   (p | q | ...)')

    def primary(self):
        t = self.next()
        k = t.kind
        if k == 'int': return ('int', t.val)
        if k == 'flt': return ('flt', t.val)
        if k == 'str': return ('str', t.val)
        if k == 'unit': return ('unit',)
        if k == 'hole': return ('hole',)
        if k == 'proj': return ('proj', t.val)
        if k == 'opsec': return ('opsec', t.text)
        if k == 'force': return ('force',)
        if k == 'holelist': return ('holelist', t.val)
        if k == 'id':
            e = ('name', t.text, t)
            while self.at('.') and not self.peek().space and not self.peek().after:
                self.next(); lab = self.next()
                if lab.kind != 'id': self.err(lab, 'expected a field name after .')
                e = ('field', e, lab.text)
            return e
        if k == 'kw':
            if t.text == 'fn':
                pat = self.pattern(); self.expect('->')
                return ('lam', pat, self.pipe())
            if t.text == 'rec':
                nt = self.peek()
                if nt.kind == 'op' and nt.text in ('(', '{', '['): return ('rec', self.primary())
                if nt.kind == 'id' and self.at('->', 1):
                    name = self.next().text; self.next()
                    return ('recn', name, self.pipe())
                return ('recall',)
            self.err(t, f"unexpected keyword '{t.text}'")
        if k == 'op':
            if t.text == '(':
                lanes = []
                while True:
                    label = None
                    if self.peek().kind == 'id' and self.at(':', 1): label = self.next().text; self.next()
                    lanes.append((label, self.pipe()))
                    if not self.accept('|'): break
                self.expect(')')
                return ('par', lanes)
            if t.text == '{':
                arms = []
                while True:
                    nt = self.peek()
                    if nt.kind == 'kw' and nt.text == 'else':
                        self.next(); self.expect('->'); arms.append((True, self.pipe()))
                    else:
                        arms.append((False, self.pipe()))
                    if self.accept(';'):
                        if self.at('}'): break
                        continue
                    break
                self.expect('}')
                return ('br', arms, t)
            if t.text == '[':
                e = self.pipe(); self.expect(']')
                return ('box', e)
            if t.text == '<':
                items = [self.pipe()]
                while self.accept('|'): items.append(self.pipe())
                self.expect('>')
                return ('list', items)
        self.err(t, f"unexpected '{t.text or 'end of input'}'")


# =============================================================================
# 3. Desugar  surface AST -> Core
#    Core atoms:  seq par br proj box force rec recall const flt str prim prim1 call var lam lbl field
#                 + derived sensors:  sense pred   + cons / mklist / unit / nil / id
# =============================================================================
def seq(*a):
    out = []
    for x in a:
        out += x[1] if x[0] == 'seq' else [x]
    return out[0] if len(out) == 1 else ('seq', out)


def par(*a): return ('par', list(a))
def P(i): return ('proj', i)


ID, NIL, CONS, SC, RECALL, REV = ('id',), ('nil',), ('cons',), ('sense', 'cons'), ('recall',), ('call', 'pnRev')
BUILTIN1 = {'sqrt', 'floatToBits', 'bitsToFloat'}


def core_map(f):
    up = seq(par(seq(P(1), P(1)), seq(par(seq(P(1), P(0), f), P(0)), CONS)), RECALL)
    loop = ('rec', seq(par(P(1), seq(P(0), SC)), ('br', up, P(0))))
    return seq(par(ID, NIL), loop, REV)


def core_filter(s):
    """s : a sensor function  A => B +| C ;  keeps the payload of the up arm"""
    keep = seq(par(P(1), seq(par(P(2), P(0)), CONS)), RECALL)
    skip = seq(par(P(1), P(0)), RECALL)
    step = seq(par(P(0), seq(P(1), P(1)), seq(P(1), P(0), s)), ('br', keep, skip))
    loop = ('rec', seq(par(P(1), seq(P(0), SC)), ('br', step, P(0))))
    return seq(par(ID, NIL), loop, REV)


def core_fold(f, swap):
    newacc = seq(par(seq(P(1), P(0)), P(0)), f) if swap else seq(par(P(0), seq(P(1), P(0))), f)
    up = seq(par(newacc, seq(P(1), P(1))), RECALL)
    return ('rec', seq(par(P(0), seq(P(1), SC)), ('br', up, P(0))))


def core_iter(f):
    """x -> Stream A  where  Stream A := [ () => (A | Stream A) ]"""
    X = '$it'
    body = ('lam', ('pid', X), seq(('unit',), ('box', par(('var', X), seq(('var', X), f, RECALL)))))
    return ('rec', body)


PRELUDE = r"""
pnRevOnto := rec ( ( #1 | (#0 -> (:)?) ) -> {
               ( (#1 -> #1) | ( ((#1 -> #0) | #0) -> (:) ) ) -> rec ;
               #0 } );
pnRev     := (_ | <>) -> pnRevOnto;
pnAppend  := ( (#0 -> pnRev) | #1 ) -> pnRevOnto;
"""


def static_sum(t):
    k = t[0]
    if k in ('sense', 'pred'): return True
    if k == 'seq': return static_sum(t[1][-1])
    if k == 'par': return any(static_sum(l) for l in t[1])
    if k == 'lam': return static_sum(t[2])
    return False


def pat_names(p):
    k = p[0]
    if k == 'pid': return [p[1]]
    if k == 'ptup': return [n for q in p[1] for n in pat_names(q)]
    return []


class Desugar:
    def __init__(self, defs):
        self.defs = defs

    def top(self, ast):
        # `name := (a | b | c) -> body`  ==  `fn (a | b | c) -> body`   (spec 3, parameter shorthand)
        if ast[0] == 'seq' and ast[1][0][0] == 'par':
            lanes = ast[1][0][1]
            names = [l[1] for lb, l in lanes if lb is None and l[0] == 'name']
            if len(lanes) > 1 and len(names) == len(lanes) and \
               not any(n in self.defs or n in BUILTIN1 for n in names):
                body = ast[1][1:]
                return self.d(('lam', ('ptup', [('pid', n) for n in names]),
                               body[0] if len(body) == 1 else ('seq', body)), {})
        return self.d(ast, {})

    def d(self, n, sc):
        k = n[0]
        d = lambda x, s=sc: self.d(x, s)
        if k == 'int': return ('const', n[1])
        if k == 'flt': return ('flt', n[1])
        if k == 'str': return ('str', n[1])
        if k == 'unit': return ('unit',)
        if k == 'hole': return ID
        if k == 'proj': return n
        if k == 'force': return ('force',)
        if k == 'recall': return RECALL
        if k == 'holelist': return NIL if n[1] == 0 else ('mklist', n[1])
        if k == 'opsec':
            o = n[1]
            if o == ':': return CONS
            if o == '++': return ('call', 'pnAppend')
            return ('prim', '==' if o == '=' else o)
        if k == 'name':
            nm, tk = n[1], n[2]
            if nm in sc: return RECALL if sc[nm] == 'recall' else ('var', nm)
            if nm in self.defs: return ('call', nm)
            if nm in BUILTIN1: return ('prim1', nm)
            raise PipeError(f"{tk.line}:{tk.col}: undefined name '{nm}'")
        if k == 'field': return ('field', d(n[1]), n[2], [None])
        if k == 'lam':
            s2 = dict(sc)
            for nm in pat_names(n[1]): s2[nm] = 'var'
            return ('lam', n[1], self.d(n[2], s2))
        if k == 'rec': return ('rec', d(n[1]))
        if k == 'recn':
            s2 = dict(sc); s2[n[1]] = 'recall'
            return ('rec', self.d(n[2], s2))
        if k == 'seq':
            out, s = [], dict(sc)
            for st in n[1]:
                c = self.d(st, s)
                out.append(c)
                if c[0] == 'lbl':
                    for lab in c[1]:
                        if lab is not None: s[lab] = 'var'
            return seq(*out)
        if k == 'par':
            lanes = n[1]
            if len(lanes) == 1 and lanes[0][0] is None: return d(lanes[0][1])
            cl = [d(e) for _, e in lanes]
            if any(lb is not None for lb, _ in lanes): return ('lbl', [lb for lb, _ in lanes], cl)
            return ('par', cl)
        if k == 'infix': return seq(par(d(n[2]), d(n[3])), ('prim', '==' if n[1] == '=' else n[1]))
        if k == 'box': return ('box', d(n[1]))
        if k == 'list':
            items = [d(e) for e in n[1]]
            return seq(items[0], ('mklist', 1)) if len(items) == 1 else seq(par(*items), ('mklist', len(items)))
        if k == 'br':
            arms, tk = n[1], n[2]
            if arms[-1][0]:                               # guarded multi-branch ending with else
                acc = d(arms[-1][1])
                for is_else, e in reversed(arms[:-1]):
                    if is_else: raise PipeError(f"{tk.line}:{tk.col}: 'else' must be the last arm")
                    c = d(e)
                    st = c[1] if c[0] == 'seq' else [c]
                    if not static_sum(st[0]):
                        raise PipeError(f"{tk.line}:{tk.col}: a guard arm must start with a sensor, e.g. (x < 0)? -> ...")
                    acc = seq(st[0], ('br', seq(*st[1:]) if len(st) > 1 else ID, acc))
                return acc
            if len(arms) != 2:
                raise PipeError(f"{tk.line}:{tk.col}: a branch needs exactly two arms { '{ up ; down }' } or an 'else' arm")
            return ('br', d(arms[0][1]), d(arms[1][1]))
        if k == 'post':
            op, e = n[1], n[2]
            if op == '?':
                if e == ('opsec', ':'): return SC
                return ('pred', d(e))
            f = d(e)
            if op == '*': return core_map(f)
            if op == '~': return core_filter(f)
            if op == '^': return core_iter(f)
            if op == '/': return core_fold(f, False)
            return seq(par(P(0), seq(P(1), REV)), core_fold(f, True))      # '\\' foldr = reverse + swapped foldl
        if k == 'app':
            tk = n[3]
            raise PipeError(f"{tk.line}:{tk.col}: application by juxtaposition (f x) is in the grammar but its "
                            f"currying convention is not specified; write  (_ | x) -> f  instead")
        raise PipeError(f'internal: cannot desugar {k}')


def refs(t, acc):
    if t[0] == 'call': acc.add(t[1])
    for x in t[1:]:
        if isinstance(x, tuple): refs(x, acc)
        elif isinstance(x, list):
            for y in x:
                if isinstance(y, tuple): refs(y, acc)


def parse_all(src):
    """-> (core defs dict, sigs {name: tyast}, types {name: (params, tyast)})"""
    user = Parser(lex(src)).program()
    pre = Parser(lex(PRELUDE)).program()
    surface, sigs, types = {}, {}, {}
    for d in pre + user:
        kind, name = d[0], d[1]
        tk = d[-1]
        tbl = {'def': surface, 'sig': sigs, 'type': types}[kind]
        if name in tbl: raise PipeError(f"{tk.line}:{tk.col}: '{name}' is declared twice")
        tbl[name] = d[2] if kind != 'type' else (d[2], d[3])
    for name in sigs:
        if name not in surface: raise PipeError(f"signature for undefined definition '{name}'")
    if 'main' not in surface: raise PipeError("no 'main' definition")
    ds = Desugar(set(surface))
    core = {n: ds.top(a) for n, a in surface.items()}
    return core, sigs, types
