import sys

lines = [l.strip() for l in sys.stdin.readlines()]
grid = {
    r + c * 1j: v
    for r, line in enumerate(lines)
    for c, v in enumerate(line)
    if v != "."
}
h, w = len(lines), len(lines[0])
cost_and_connections = {
    "#": (0, []),
    "|": (2, [1, -1]),
    "-": (3, [1j, -1j]),
    "F": (5, [1, 1j]),
    "7": (7, [1, -1j]),
    "L": (11, [-1, 1j]),
    "J": (13, [-1, -1j]),
}
dirs = [1, 1j, -1, -1j]
in_bounds = lambda pos: 0 <= pos.real < h and 0 <= pos.imag < w


def legal(pos):
    must_connect = [
        dir
        for dir in [1, 1j, -1, -1j]
        if pos + dir in grid and -1 * dir in cost_and_connections[grid[pos + dir]][1]
    ]
    must_not_connect = [
        dir
        for dir in [1, 1j, -1, -1j]
        if not in_bounds(pos + dir)
        or (
            pos + dir in grid
            and (-1 * dir not in cost_and_connections[grid[pos + dir]][1])
        )
    ]
    options = [
        trace
        for trace, (_, connections) in cost_and_connections.items()
        if (
            trace != "#"
            and all(dir in connections for dir in must_connect)
            and all(dir not in connections for dir in must_not_connect)
        )
    ]
    if not options:
        print(
            must_connect,
            must_not_connect,
            dirs,
            [grid.get(pos + d, ".") for d in dirs],
            pos,
        )
        for r in range(h):
            print("".join(grid.get(r + c * 1j, ".") for c in range(w)))
        assert False
    return options


frontier = [1, w * 1j, h, h - 1 + w * 1j, *grid.keys()]
while frontier:
    new_frontier = {}
    for pos in frontier:
        for dir in dirs:
            if pos + dir in grid or not in_bounds(pos + dir):
                continue
            options = legal(pos + dir)
            if not options:
                assert False
            if len(options) == 1:
                new_frontier[pos + dir] = next(iter(options))

    grid |= new_frontier
    frontier = new_frontier


print(
    sum(
        cost_and_connections[trace][0] * int(1 + pos.real + 1000 * pos.imag)
        for pos, trace in grid.items()
    )
)
print(0)
