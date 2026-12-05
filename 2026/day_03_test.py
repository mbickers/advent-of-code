from pathlib import Path

from day_03 import part_a, part_b
from lib import expect

input = Path("03_input.txt").read_text()

expect(
    part_a,
    """\
.##..
.##.#
.....
#.##.
..##.
""",
    2,
)
expect(part_a, input, 331, "*")

expect(
    part_b,
    """\
....#..
.......
#......
.......
......#
.......
..#....
""",
    1,
)
expect(
    part_b,
    """\
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
""",
    6,
)
expect(part_b, input, 1369, "**")
