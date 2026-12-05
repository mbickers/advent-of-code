import sys

lines = sys.stdin.readlines()
trees, h, w = (
    tuple(
        (r, c)
        for r, line in enumerate(lines)
        for c, char in enumerate(line)
        if char == "#"
    ),
    len(lines),
    len(lines[0]),
)

squares = 0
trees_set = set(trees)
for r, c in trees:
    for size in range(1, min(w, h)):
        other_corners = [(r + size, c), (r, c + size), (r + size, c + size)]
        if all(c in trees_set for c in other_corners):
            squares += 1
print(squares)

squares = 0
trees_dict = {t: idx for idx, t in enumerate(trees)}
for idx, (t1r, t1c) in enumerate(trees):
    for t2r, t2c in trees[idx + 1 :]:
        dr, dc = t2r - t1r, t2c - t1c
        t3r, t3c = t1r - dc, t1c + dr
        t3 = t3r, t3c
        t4 = t3r + dr, t3c + dc
        if t3 in trees_dict and trees_dict[t3] > idx and t4 in trees_dict:
            squares += 1
print(squares)
