"""Minimum number of positions of a well-typed expression that generates one
given walk w (complete graph with loops on n nodes, one letter per edge).

An expression E of type (a, b) is abstracted by the set of intervals
[s, e) of w with w[s:e] in L(E).  Union is set union, concatenation is
relational composition, star is reflexive-transitive closure (free for
loop types, so always applied).  Dominance: fewer-or-equal positions and a
superset of intervals.  Since any regex for "all walks" generates w, the
result is a lower bound for the all-walks problem too.

A walk is given as its vertex sequence, e.g. 0 1 1 2 0.
"""
import sys


def solve(verts, maxw, verbose=True):
    L = len(verts) - 1
    idx = {}
    k = 0
    for s in range(L + 1):
        for e in range(s, L + 1):
            idx[(s, e)] = k
            k += 1
    # per-start bit masks for composition
    def bit(s, e):
        return 1 << idx[(s, e)]

    row_shift = [idx[(s, s)] for s in range(L + 1)]
    row_len = [L + 1 - s for s in range(L + 1)]

    def rows(x):
        return [(x >> row_shift[s]) & ((1 << row_len[s]) - 1) for s in range(L + 1)]

    def compose(x, y):
        rx, ry = rows(x), rows(y)
        out = 0
        for s in range(L + 1):
            r = rx[s]
            acc = 0
            d = 0
            while r:
                low = (r & -r).bit_length() - 1
                d += low
                mid = s + d
                acc |= ry[mid] << d      # ends relative to s
                r >>= low + 1
                d += 1
            out |= acc << row_shift[s]
        return out

    ident = {}
    def star(x, v):
        # reflexive at every index whose vertex is v, then transitive closure
        if v not in ident:
            m = 0
            for s in range(L + 1):
                if verts[s] == v:
                    m |= bit(s, s)
            ident[v] = m
        cur = x | ident[v]
        while True:
            nxt = cur | compose(cur, cur)
            if nxt == cur:
                return cur
            cur = nxt

    # several walks may be given, separated by the pseudo-vertex -1, which
    # has no edges, so no interval ever crosses a separator
    target = 0
    start = 0
    for s in range(L + 2):
        if s == L + 1 or verts[s] == -1:
            target |= bit(start, s - 1)
            start = s + 1
    first, last = verts[0], verts[-1]
    store, bylen = {}, [dict() for _ in range(maxw + 1)]

    def add(a, b, w, lang, text):
        if lang == 0:
            return
        if a == b:
            lang = star(lang, a)
            text = "(" + text + ")*"
        lst = store.setdefault((a, b), [])
        for (_, l2, _) in lst:
            if l2 | lang == l2:
                return
        lst[:] = [e for e in lst if not (e[0] == w and e[1] | lang == lang)]
        lst.append((w, lang, text))
        cur = bylen[w].setdefault((a, b), [])
        cur[:] = [e for e in cur if not (e[0] | lang == lang)]
        cur.append((lang, text))

    edges = {}
    for s in range(L):
        if verts[s] == -1 or verts[s + 1] == -1:
            continue
        edges.setdefault((verts[s], verts[s + 1]), 0)
        edges[(verts[s], verts[s + 1])] |= bit(s, s + 1)

    for w in range(1, maxw + 1):
        if w == 1:
            for (a, b), lang in edges.items():
                add(a, b, 1, lang, f"{a}{b}")
        for x in range(1, w):
            for (a, c), xs in list(bylen[x].items()):
                for (c2, b), ys in list(bylen[w - x].items()):
                    if c2 != c:
                        continue
                    for lx, tx in list(xs):
                        for ly, ty in list(ys):
                            add(a, b, w, compose(lx, ly), tx + " " + ty)
            if x <= w - x:
                for (a, b), xs in list(bylen[x].items()):
                    ys = bylen[w - x].get((a, b))
                    if not ys:
                        continue
                    for lx, tx in list(xs):
                        for ly, ty in list(ys):
                            add(a, b, w, lx | ly, "(" + tx + " | " + ty + ")")
        hit = None
        for (_, lang, text) in store.get((verts[0], verts[-1]), []):
            if lang & target == target:
                hit = text
        if verbose:
            print(f"positions {w}: kept {sum(len(v) for v in store.values())}",
                  ("HIT " + hit) if hit else "", flush=True)
        if hit:
            return w, hit
    return None, None


if __name__ == "__main__":
    maxw = int(sys.argv[1])
    verts = list(map(int, sys.argv[2:]))
    print("length", len(verts) - 1)
    print(solve(verts, maxw))
