from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_03.py")


expect(
    """\
.##..
.##.#
.....
#.##.
..##.
""",
    2,
    None,
)

expect(
    """\
....#..
.......
#......
.......
......#
.......
..#....
""",
    None,
    1,
)
expect(
    """\
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
""",
    None,
    6,
)
expect(Path(__file__).with_name("03_input.txt").read_text(), 331, 1369)

print("done")
