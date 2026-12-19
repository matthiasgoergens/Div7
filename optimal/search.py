"""Exhaustive shortest-regex search for small analogues: base-b numerals
(non-empty, leading zeros allowed) divisible by n.

Languages are represented by their truncation to words of length <= m, as a
big-int bitset.  Truncation is a congruence for |, concatenation and the
postfix operators, so keeping only the shortest regex per (truncated language,
syntactic class) loses nothing: if no regex of length <= k has the target's
truncation, then no regex of length <= k matches the target.  Hence the first
length at which the target truncation appears is a sound LOWER bound; a
witness at that length is then checked exactly.

Syntax counted (GNU ERE): digits, bracket expressions [..] (k digits cost k+2;
we don't use ranges, which only matter for >= 4 consecutive digits), ( ),
|, empty branches (e.g. "x|" = x or empty), and postfix * + ?.
Classes: ATOM (may take a postfix operator), CAT (may be a concatenation
operand), ANY.
"""
import itertools
import sys


def setup(b, m):
    off = [0]
    for l in range(m + 1):
        off.append(off[-1] + b ** l)
    return off


def main(b, n, m, maxlen):
    off = setup(b, m)
    nbits = off[m + 1]
    seg_mask = [((1 << (b ** l)) - 1) << off[l] for l in range(m + 1)]

    def seg(x, l):
        return (x >> off[l]) & ((1 << (b ** l)) - 1)

    EPS = 1 << off[0]

    def cat(x, y):
        r = 0
        for l1 in range(m + 1):
            s1 = seg(x, l1)
            if not s1:
                continue
            for l2 in range(m + 1 - l1):
                s2 = seg(y, l2)
                if not s2:
                    continue
                base_off = off[l1 + l2]
                sh = b ** l2
                u = 0
                t = s1
                while t:
                    if t & 1:
                        r |= s2 << (base_off + u * sh)
                    t >>= 1
                    u += 1
        return r

    def star(x):
        s = EPS
        while True:
            s2 = s | cat(s, x)
            if s2 == s:
                return s
            s = s2

    def plus(x):
        return cat(x, star(x))

    # target truncation
    tgt = 0
    for l in range(1, m + 1):
        for v in range(b ** l):
            if v % n == 0:
                tgt |= 1 << (off[l] + v)

    ATOM, CAT, ANY = 0, 1, 2
    best = [dict(), dict(), dict()]   # lang -> (len, string) for each class (class c includes stricter ones)
    bylen = [[[] for _ in range(maxlen + 1)] for _ in range(3)]  # new langs at exact length per class

    def add(cls, lang, s):
        L = len(s)
        for c in range(cls, 3):
            if lang not in best[c]:
                best[c][lang] = s
                bylen[c][L].append(lang)

    digits = list(range(b))
    for L in range(1, maxlen + 1):
        # atoms
        if L == 1:
            for d in digits:
                add(ATOM, 1 << (off[1] + d), str(d))
        if 4 <= L <= b + 2:
            for ds in itertools.combinations(digits, L - 2):
                lang = 0
                for d in ds:
                    lang |= 1 << (off[1] + d)
                add(ATOM, lang, "[" + "".join(map(str, ds)) + "]")
        if L == 2:
            add(ATOM, EPS, "()")
        if L >= 3:
            for lang in list(bylen[ANY][L - 2]):
                add(ATOM, lang, "(" + best[ANY][lang] + ")")
        if L >= 2:
            for lang in list(bylen[ATOM][L - 1]):
                s = best[ATOM][lang]
                add(ATOM, star(lang), s + "*")
                add(ATOM, plus(lang), s + "+")
                add(ATOM, lang | EPS, s + "?")
        # concatenations: X (CAT, length i) Y (ATOM, length L-i)
        for i in range(1, L):
            xs = bylen[CAT][i]
            for x in list(xs):
                for y in list(bylen[ATOM][L - i]):
                    add(CAT, cat(x, y), best[CAT][x] + best[ATOM][y])
        # combine with shorter-but-older entries too: all CAT of len i (any age) with ATOM of len L-i
        # (bylen holds each language once, at its shortest length, so iterating
        #  bylen over all i covers every shortest pair)
        # alternations: X (ANY, length i) | Y (CAT, length L-1-i), and empty branch X|
        for i in range(1, L - 1):
            for x in list(bylen[ANY][i]):
                for y in list(bylen[CAT][L - 1 - i]):
                    add(ANY, x | y, best[ANY][x] + "|" + best[CAT][y])
        if L >= 2:
            for x in list(bylen[ANY][L - 1]):
                add(ANY, x | EPS, best[ANY][x] + "|")
        cnt = [sum(len(bylen[c][k]) for k in range(L + 1)) for c in range(3)]
        hit = best[ANY].get(tgt)
        print(f"len {L}: languages atom/cat/any = {cnt}", "HIT " + hit if hit else "", flush=True)
        if hit:
            return L, hit
    return None, None


if __name__ == "__main__":
    b, n, m, maxlen = map(int, sys.argv[1:5])
    print(main(b, n, m, maxlen))
