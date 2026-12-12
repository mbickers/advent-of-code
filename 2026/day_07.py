import re
import sys

lines = sys.stdin.readlines()
midpoints = []
offsets = {}


def add_offset(s, e, o):
    if s == e:
        return
    offsets[s, e] = o
    offsets[e, s] = -o[0], -o[1]


pos = {}
for line in lines:
    if match := re.match(r"(\w+) is between (\w+) and (\w+)", line):
        mid, e0, e1 = match.groups()
        midpoints.append((mid, e0, e1))
        midpoints.append((mid, e1, e0))
    elif match := re.match(r"(\w+) is at ([\+\-\d]+),([\+\-\d]+)", line):
        p, x, y = match.groups()
        pos[p] = (int(x), int(y))
    elif match := re.match(r"(\w+) is ([\+\-\d]+),([\+\-\d]+) from (\w+)", line):
        e, x, y, s = match.groups()
        x, y = int(x), int(y)
        add_offset(s, e, (x, y))

for m1, s1, e1 in midpoints:
    for m2, s2, e2 in midpoints:
        get_offset = lambda a, b: offsets.get((a, b)) if a != b else (0, 0)
        if (o := get_offset(s1, s2)) is not None and o == get_offset(e1, e2):
            add_offset(m1, m2, o)
        if (o := get_offset(e1, e2)) is not None and o == get_offset(m1, m2):
            add_offset(s1, s2, o)
        if (o := get_offset(s1, s2)) is not None and o == get_offset(m1, m2):
            add_offset(e1, e2, o)

already_known = None
while already_known != len(pos):
    already_known = len(pos)
    for mid, e0, e1 in midpoints:
        if e0 in pos and e1 in pos:
            pos[mid] = (
                (pos[e0][0] + pos[e1][0]) / 2,
                (pos[e0][1] + pos[e1][1]) / 2,
            )
        for e, t in [(e0, e1), (e1, e0)]:
            if mid in pos and e in pos:
                pos[t] = (
                    pos[mid][0] * 2 - pos[e][0],
                    pos[mid][1] * 2 - pos[e][1],
                )
    for (s, e), offset in offsets.items():
        if s in pos:
            pos[e] = pos[s][0] + offset[0], pos[s][1] + offset[1]

p = pos["SHOVEL"]
print(f"{int(p[0])},{int(p[1])}")
if len(lines) > 10:
    p = pos["X"]
print(f"{int(p[0])},{int(p[1])}")
