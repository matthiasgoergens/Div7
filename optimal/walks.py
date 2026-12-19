"""Walk lists for cover.cpp.

  walks.py simple t            all simple paths 0 -> t+1 through {1..t}
  walks.py caps m c1 c2 ...    walks 0 -> t+1 through {1..t} with at most m
                               edges, vertex k visited at most ck times
                               (ck = 0 means unlimited)
  walks.py closed n m          closed walks at 0 in K_n with at most m edges
"""
import sys, itertools

kind = sys.argv[1]
out = []
if kind == "simple":
    t = int(sys.argv[2])
    for k in range(t + 1):
        for s in itertools.permutations(range(1, t + 1), k):
            out.append([0, *s, t + 1])
elif kind == "caps":
    m = int(sys.argv[2])
    caps = list(map(int, sys.argv[3:]))
    t = len(caps)
    def rec(w, cnt):
        out.append(w + [t + 1])
        if len(w) >= m:
            return
        for v in range(1, t + 1):
            if caps[v - 1] and cnt[v - 1] >= caps[v - 1]:
                continue
            cnt[v - 1] += 1
            rec(w + [v], cnt)
            cnt[v - 1] -= 1
    rec([0], [0] * t)
elif kind == "closed":
    n, m = int(sys.argv[2]), int(sys.argv[3])
    for k in range(m):
        for s in itertools.product(range(n), repeat=k):
            out.append([0, *s, 0])
for w in out:
    print(*w)
