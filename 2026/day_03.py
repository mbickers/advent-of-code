from lib import Vector, expect


def parse(input):
    lines = input.splitlines()
    return (
        tuple(
            Vector((r, c))
            for r, line in enumerate(lines)
            for c, char in enumerate(line)
            if char == "#"
        ),
        len(lines),
        len(lines[0]),
    )


def part_a(input):
    trees, h, w = parse(input)
    squares = 0
    trees_set = set(trees)
    for p in trees:
        for size in range(1, min(w, h)):
            other_corners = [p + (size, 0), p + (0, size), p + (size, size)]
            if all(c in trees_set for c in other_corners):
                squares += 1
    return squares


expect(
    part_a,
    2,
    input="""\
.##..
.##.#
.....
#.##.
..##.
""",
)
expect(part_a, 331)


def part_b(input):
    trees, h, w = parse(input)
    squares = 0
    trees_dict = {t: idx for idx, t in enumerate(trees)}
    for idx, t1 in enumerate(trees):
        for t2 in trees[idx + 1 :]:
            d = t2 - t1
            t3 = t1 + d.rot_ccw_90()
            t4 = t3 + d
            if t3 in trees_dict and trees_dict[t3] > idx and t4 in trees_dict:
                squares += 1
    return squares


expect(
    part_b,
    1,
    input="""\
....#..
.......
#......
.......
......#
.......
..#....
""",
)
expect(
    part_b,
    6,
    input="""\
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
""",
)
# 4144 too high
expect(
    part_b,
    1369,
)
