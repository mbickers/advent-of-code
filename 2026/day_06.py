import sys
from collections import defaultdict

lines = sys.stdin.readlines()
connections = defaultdict(set)
for line in lines:
    src, dsts = line.split("-")
    src = int(src)
    dsts = [int(dst) for dst in dsts.split(",")]
    connections[src].update(dsts)
    for dst in dsts:
        connections[dst].add(src)

size = int(len(connections) ** 0.5)
grid = []
placed = set()


def choose_unplaced(seq):
    choice = next(iter(x for x in seq if x not in placed))
    placed.add(choice)
    return choice


for r in range(size):
    line = []
    for c in range(size):
        if not grid and not line:
            choice = choose_unplaced(
                x for x, links in connections.items() if len(links) == 2
            )
        elif not grid:
            choice = choose_unplaced(
                x for x in connections[line[-1]] if len(connections[x]) <= 3
            )
        elif not line:
            choice = choose_unplaced(
                x for x in connections[grid[-1][0]] if len(connections[x]) <= 3
            )
        else:
            choice = choose_unplaced(connections[line[-1]] & connections[grid[-1][c]])
        line.append(choice)
    grid.append(line)

print(grid[size // 2][size // 2])

if size < 4:
    print(0)
    raise SystemExit(0)

coordinates = {
    light: (r, c) for r, row in enumerate(grid) for c, light in enumerate(row)
}
requirements = {
    1: (47, 30),
    2: (29, 59),
    3: (56, 35),
}
for rotations in range(3):
    for flip in [True, False]:

        def transform(p, rotations=rotations, flip=flip):
            r, c = p
            r, c = (r - size // 2, c - size // 2)
            for _ in range(rotations):
                r, c = -c, r
            if flip:
                r = size // 2 - r
            return r + size // 2, c + size // 2

        def transform_with_offset(p, transform=transform):
            l1r, l1c = transform(coordinates[1])
            tr, tc = requirements[1][0] - l1r, requirements[1][1] - l1c
            r, c = transform(p)
            return r + tr, c + tc

        if all(
            transform_with_offset(coordinates[id]) == target
            for id, target in requirements.items()
        ):
            target = transform_with_offset(coordinates[2026])
            print(f"{target[0]},{target[1]}")
            raise SystemExit(0)

raise ValueError
