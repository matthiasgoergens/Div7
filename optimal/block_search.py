"""Character-level typed dominance search for one block P(i, T, j) of the
base-10 mod-7 automaton: cheapest well-typed expression covering every walk
i -> j whose intermediate residues lie in T (i, j not in T), truncated to
walks of at most m digits.  Same proved shortcuts as typed_search.py; atoms
are restricted to edges with source in T+{i} and destination in T+{j}.

A word is stored as its sequence of (destination, digit variant) symbols.

usage: block_search.py i j m maxlen t1 t2 ...
"""
import sys

ATOM, CAT, ANY = 0, 1, 2
N, MULT, BASE = 7, 3, 10


def run(i0, j0, T, m, maxlen, verbose=True, full=False):
    dests = list(T) + [j0]
    srcs = list(T) + [i0]
    # full=True: a two-digit class is only ever used whole ([18] or 1|8); this
    # restricted search finds candidates but proves no lower bound
    b = len(dests) if full else 2 * len(dests)
    off = [0]
    for l in range(m + 1):
        off.append(off[-1] + b ** l)
    seglen = [b ** l for l in range(m + 1)]
    segmask = [(1 << seglen[l]) - 1 for l in range(m + 1)]
    EPS = 1

    def cat(x, y):
        r = 0
        for l1 in range(m + 1):
            s1 = (x >> off[l1]) & segmask[l1]
            if not s1:
                continue
            for l2 in range(m + 1 - l1):
                s2 = (y >> off[l2]) & segmask[l2]
                if not s2:
                    continue
                base_off = off[l1 + l2]
                sh = seglen[l2]
                u = 0
                t = s1
                while t:
                    low = (t & -t).bit_length() - 1
                    u += low
                    r |= s2 << (base_off + u * sh)
                    t >>= low + 1
                    u += 1
        return r

    def star(x):
        s = EPS
        while True:
            s2 = s | cat(s, x)
            if s2 == s:
                return s
            s = s2

    def sym(d, y):
        return dests.index(y) if full else 2 * dests.index(y) + d // N

    # target
    tgt = 0
    def walk(q, l, v):
        nonlocal tgt
        for d in range(BASE):
            y = (MULT * q + d) % N
            if y not in dests:
                continue
            v2 = v * b + sym(d, y)
            if y == j0:
                tgt |= 1 << (off[l + 1] + v2)
            if y in T and l + 1 < m:
                walk(y, l + 1, v2)
    walk(i0, 0, 0)

    store = [dict() for _ in range(3)]
    bylen = [[dict() for _ in range(maxlen + 1)] for _ in range(3)]

    def add(cls, i, j, cost, lang, text):
        for c in range(cls, 3):
            lst = store[c].setdefault((i, j), [])
            dominated = False
            for (_, l2, _) in lst:
                if l2 | lang == l2:
                    dominated = True
                    break
            if dominated:
                continue
            lst[:] = [e for e in lst if not (e[0] == cost and e[1] | lang == lang)]
            lst.append((cost, lang, text))
            cur = bylen[c][cost].setdefault((i, j), [])
            cur[:] = [e for e in cur if not (e[0] | lang == lang)]
            cur.append((lang, text))

    for L in range(1, maxlen + 1):
        for x in srcs:
            cls = {}
            for d in range(BASE):
                y = (MULT * x + d) % N
                if y in dests:
                    cls.setdefault(y, []).append(d)
                    if L == 1 and not full:
                        add(ATOM, x, y, 1, 1 << (off[1] + sym(d, y)), str(d))
            for y, ds in cls.items():
                if full and len(ds) == 1 and L == 1:
                    add(ATOM, x, y, 1, 1 << (off[1] + sym(ds[0], y)), str(ds[0]))
                if full and len(ds) == 2 and L == 3:
                    add(ANY, x, y, 3, 1 << (off[1] + sym(ds[0], y)), "|".join(map(str, ds)))
                if len(ds) == 2 and L == 4:
                    lang = 0
                    for d in ds:
                        lang |= 1 << (off[1] + sym(d, y))
                    add(ATOM, x, y, 4, lang, "[" + "".join(map(str, ds)) + "]")
        if L == 2:
            for x in T:
                add(ATOM, x, x, 2, EPS, "()")
        if L >= 3:
            for (i, j), lst in list(bylen[ANY][L - 2].items()):
                for lang, text in list(lst):
                    add(ATOM, i, j, L, lang, "(" + text + ")")
        if L >= 2:
            for (i, j), lst in list(bylen[ATOM][L - 1].items()):
                if i != j:
                    continue
                for lang, text in list(lst):
                    add(ATOM, i, i, L, star(lang), text + "*")
        for a in range(1, L):
            for (i, k), xs in list(bylen[CAT][a].items()):
                for j in dests:
                    ys = bylen[ATOM][L - a].get((k, j))
                    if not ys:
                        continue
                    for x, tx in list(xs):
                        for y, ty in list(ys):
                            add(CAT, i, j, L, cat(x, y), tx + ty)
        for a in range(1, L - 1):
            for (i, j), xs in list(bylen[ANY][a].items()):
                ys = bylen[CAT][L - 1 - a].get((i, j))
                if not ys:
                    continue
                for x, tx in list(xs):
                    for y, ty in list(ys):
                        add(ANY, i, j, L, x | y, tx + "|" + ty)
        if L >= 2:
            for (i, j), xs in list(bylen[ANY][L - 1].items()):
                if i == j:
                    for x, tx in list(xs):
                        add(ANY, i, i, L, x | EPS, tx + "|")
        hits = [None] * 3
        for c in range(3):
            for (cost, lang, text) in store[c].get((i0, j0), []):
                if lang & tgt == tgt and hits[c] is None:
                    hits[c] = (cost, text)
        if verbose:
            sizes = [sum(len(v) for v in store[c].values()) for c in range(3)]
            print(f"cost {L}: kept atom/cat/any = {sizes}", hits, flush=True)
        if hits[ATOM]:
            return hits
    return None


if __name__ == "__main__":
    args = [a for a in sys.argv[1:] if a != "--full"]
    i0, j0, m, maxlen = map(int, args[:4])
    T = list(map(int, args[4:]))
    print(run(i0, j0, T, m, maxlen, full="--full" in sys.argv))
