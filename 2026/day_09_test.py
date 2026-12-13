from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_09.py")

expect(
    """\
...#..
......
F...F.
L..7..
......
...#..
""",
    290521,
    662985,
)

expect(
    """\
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
""",
    1853455,
    2663193,
)

expect(
    Path("09_input.txt").read_text(),
    8088006628,
    None,
)

print("done")
