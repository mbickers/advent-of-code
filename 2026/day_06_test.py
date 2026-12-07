from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_06.py")

expect(
    """\
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
""",
    6,
    None,
)

expect(
    Path("06_input.txt").read_text(),
    770,
    None,
)

print("done")
