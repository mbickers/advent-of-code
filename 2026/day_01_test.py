from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_01.py")


expect(
    """\
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
""",
    186276,
    193050,
)

expect(
    Path("01_input.txt").read_text(),
    82169685,
    201179790,
)

print("done")
