from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_07.py")

expect(
    """\
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
""",
    "10185,13797",
    None,
)

expect(
    Path("07_input.txt").read_text(),
    "18515,12864",
    "11803,12166",
)

print("done")
