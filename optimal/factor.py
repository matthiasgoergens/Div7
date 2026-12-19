"""Language-preserving left/right factoring of alternations:

    X A | X B  ->  X (A|B)        A X | B X  ->  (A|B) X
    X | X A    ->  X A?           (an empty remainder becomes an optional)

Applied greedily (largest saving first), bottom-up, on opt.Node trees.
"""
import sys
from opt import Node, ALT, CAT, ATOM, alt, cat

EPS = None  # marker for the empty word in term lists


def key(n):
    return n.render(ATOM)


def terms_of(n):
    """An alternation as (digit set, list of factor tuples)."""
    if n.kind == "alt":
        return set(n.syms), [tuple(m.kids) if m.kind == "cat" else (m,) for m in n.kids]
    if n.kind == "sym":
        return set(n.syms), []
    return set(), [tuple(n.kids) if n.kind == "cat" else (n,)]


def term_node(t):
    if len(t) == 0:
        return EPS
    return t[0] if len(t) == 1 else cat(*t)


def build_sum(syms, terms):
    parts = [term_node(t) for t in terms]
    has_eps = EPS in parts
    parts = [p for p in parts if p is not EPS]
    if syms:
        parts.insert(0, Node("sym", syms=frozenset(syms)))
    if not parts:
        return EPS
    n = parts[0] if len(parts) == 1 else alt(*parts)
    if has_eps:
        n = Node("opt", (n,))
    return n


def factor_sum(syms, terms):
    """Greedily factor a sum of terms; returns a Node (never EPS here)."""
    terms = list(terms)
    while True:
        best = None
        for side in (0, -1):
            groups = {}
            for idx, t in enumerate(terms):
                if t:
                    groups.setdefault(key(t[side]), []).append(idx)
            for k, idxs in groups.items():
                if len(idxs) < 2:
                    continue
                X = terms[idxs[0]][side]
                saving = (len(idxs) - 1) * X.cost[CAT] - 2
                if best is None or saving > best[0]:
                    best = (saving, side, idxs, X)
        if best is None or best[0] <= 0:
            break
        _, side, idxs, X = best
        rests = [terms[i][1:] if side == 0 else terms[i][:-1] for i in idxs]
        inner = factor_sum(set(), rests)
        if inner is EPS:
            new = (X,)
        else:
            new = (X, inner) if side == 0 else (inner, X)
        terms = [t for i, t in enumerate(terms) if i not in idxs] + [new]
    return build_sum(syms, terms)


def factor(n):
    if n.kind == "sym":
        return n
    kids = tuple(factor(k) for k in n.kids)
    if n.kind == "alt":
        rebuilt = Node("alt", kids + ((Node("sym", syms=n.syms),) if n.syms else ()))
        s, ts = terms_of(rebuilt)
        return factor_sum(s, ts)
    if n.kind == "cat":
        return cat(*kids)
    return Node(n.kind, kids)


if __name__ == "__main__":
    import opt
    r = opt.solve()
    f = factor(r)
    s = f.render()
    print(r.cost[ALT], "->", len(s), file=sys.stderr)
    print(s)
