"""Search for short EREs for decimal multiples of N (default 7).

P(i,T,j) = non-empty paths i -> j in the mod-N automaton whose intermediate
states lie in T (T may contain i and j).  For k in T, S = T - {k}:

  last  : P(i,T,j) = P(i,S,j) | P(i,T,k) P(k,S,j)
  first : P(i,T,j) = P(i,S,j) | P(i,S,k) P(k,T,j)
  star  : P(i,T,j) = P(i,S,j) | P(i,S,k) P(k,S,k)* P(k,S,j)
  k=i   : P(i,T,j) = P(i,S,i)* P(i,S,j)
  k=j   : P(i,T,j) = P(i,S,j) P(j,S,j)*
  k=i=j : P(i,T,i) = P(i,S,i)+

For every subproblem we keep the cheapest node for each syntactic context
(0: alternative / top level, 1: concatenation factor, 2: operand of a postfix
operator) and relax to a fixpoint.
"""
import sys

ALT, CAT, ATOM = 0, 1, 2


def class_len(ds):
    ds = sorted(ds)
    if len(ds) == 1:
        return 1
    n, i = 2, 0
    while i < len(ds):
        j = i
        while j + 1 < len(ds) and ds[j + 1] == ds[j] + 1:
            j += 1
        run = j - i + 1
        n += 3 if run >= 3 else run
        i = j + 1
    return n


def class_str(ds):
    ds = sorted(ds)
    if len(ds) == 1:
        return str(ds[0])
    out, i = [], 0
    while i < len(ds):
        j = i
        while j + 1 < len(ds) and ds[j + 1] == ds[j] + 1:
            j += 1
        if j - i + 1 >= 3:
            out.append(f"{ds[i]}-{ds[j]}")
        else:
            out.extend(str(d) for d in ds[i:j + 1])
        i = j + 1
    return "[" + "".join(out) + "]"


class Node:
    __slots__ = ("kind", "kids", "syms", "cost")

    def __init__(self, kind, kids=(), syms=frozenset()):
        self.kind, self.kids, self.syms = kind, kids, syms
        if kind == "sym":
            c = class_len(syms)
            self.cost = (c, c, c)
        elif kind == "alt":
            flat, U = [], set()
            for k in kids:
                if k.kind == "alt":
                    U |= k.syms
                for m in (k.kids if k.kind == "alt" else (k,)):
                    if m.kind == "sym":
                        U |= m.syms
                    else:
                        flat.append(m)
            self.kids, self.syms = tuple(flat), frozenset(U)
            toks = []
            if U:
                if 2 * len(U) - 1 <= class_len(U):
                    toks = [1] * len(U)
                else:
                    toks = [class_len(U)]
            toks += [m.cost[ALT] for m in flat]
            if len(toks) == 1:
                # degenerate: a single alternative
                raise ValueError("alt with one member")
            t = sum(toks) + len(toks) - 1
            self.cost = (t, t + 2, t + 2)
        elif kind == "cat":
            flat = []
            for k in kids:
                flat.extend(k.kids if k.kind == "cat" else (k,))
            self.kids = tuple(flat)
            t = sum(m.cost[CAT] for m in flat)
            self.cost = (t, t, t + 2 if len(flat) > 1 else t)
        else:  # star plus opt
            t = kids[0].cost[ATOM] + 1
            self.cost = (t, t, t)

    def render(self, ctx=ALT):
        k = self.kind
        if k == "sym":
            return class_str(self.syms)
        if k == "alt":
            parts = []
            U = self.syms
            if U:
                if 2 * len(U) - 1 <= class_len(U):
                    parts += [str(d) for d in sorted(U)]
                else:
                    parts.append(class_str(U))
            parts += [m.render(ALT) for m in self.kids]
            s = "|".join(parts)
            return s if ctx == ALT else "(" + s + ")"
        if k == "cat":
            s = "".join(m.render(CAT) for m in self.kids)
            return s if ctx != ATOM or len(self.kids) == 1 else "(" + s + ")"
        op = {"star": "*", "plus": "+", "opt": "?"}[k]
        return self.kids[0].render(ATOM) + op


def alt(*xs):
    return Node("alt", xs)


def cat(*xs):
    return Node("cat", xs)


def star(x):
    return Node("star", (x,))


def plus(x):
    return Node("plus", (x,))


def solve(N=7, base=10, forms=("last", "first", "star", "ends"), mult=None):
    mult = base if mult is None else mult
    Q = range(N)
    sym_of = {}
    for i in Q:
        for d in range(base):
            j = (mult * i + d) % N
            sym_of.setdefault((i, j), set()).add(d)
    best = {}  # (i, T, j) -> [node per ctx]

    def offer(key, node):
        cur = best.get(key)
        if cur is None:
            best[key] = [node, node, node]
            return True
        changed = False
        for c in (ALT, CAT, ATOM):
            if node.cost[c] < cur[c].cost[c]:
                cur[c] = node
                changed = True
        return changed

    for i in Q:
        for j in Q:
            if (i, j) in sym_of:
                offer((i, 0, j), Node("sym", syms=frozenset(sym_of[(i, j)])))

    masks = sorted(range(1, 1 << N), key=lambda m: bin(m).count("1"))
    for T in masks:
        changed = True
        while changed:
            changed = False
            for i in Q:
                for j in Q:
                    for k in Q:
                        if not T >> k & 1:
                            continue
                        S = T & ~(1 << k)
                        # None = empty language; "E" = the empty word (only as a star of None)
                        def g(a, b, M, c):
                            v = best.get((a, M, b))
                            return None if v is None else v[c]

                        def nstar(x):
                            return "E" if x is None else star(x)

                        def ncat(*xs):
                            if any(x is None for x in xs):
                                return None
                            xs = [x for x in xs if x != "E"]
                            return xs[0] if len(xs) == 1 else cat(*xs)

                        def nalt(*xs):
                            xs = [x for x in xs if x is not None]
                            if not xs:
                                return None
                            return xs[0] if len(xs) == 1 else alt(*xs)

                        cands = []
                        if k == i == j:
                            x = g(i, i, S, ATOM)
                            cands.append(None if x is None else plus(x))
                        elif k == i:
                            cands.append(ncat(nstar(g(i, i, S, ATOM)), g(i, j, S, CAT)))
                        elif k == j:
                            cands.append(ncat(g(i, j, S, CAT), nstar(g(j, j, S, ATOM))))
                        else:
                            base_ = g(i, j, S, ALT)
                            if "star" in forms:
                                cands.append(nalt(base_, ncat(g(i, k, S, CAT), nstar(g(k, k, S, ATOM)), g(k, j, S, CAT))))
                            if "last" in forms and (i, T, k) in best:
                                cands.append(nalt(base_, ncat(g(i, k, T, CAT), g(k, j, S, CAT))))
                            if "first" in forms and (k, T, j) in best:
                                cands.append(nalt(base_, ncat(g(i, k, S, CAT), g(k, j, T, CAT))))
                        for c in cands:
                            if c is not None and offer((i, T, j), c):
                                changed = True
    full = (1 << N) - 1
    solve.best = best
    return best[(0, full, 0)][ALT]


if __name__ == "__main__":
    forms = sys.argv[1].split(",") if len(sys.argv) > 1 else ("last", "first", "star", "ends")
    r = solve(forms=forms)
    s = r.render()
    print(len(s), r.cost[ALT], file=sys.stderr)
    print(s)
