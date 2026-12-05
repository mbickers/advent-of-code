from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_DAY.py")

expect(
    """\
example
""",
    0,
    None,
)

expect(
    Path("DAY_input.txt").read_text(),
    None,
    None,
)

print("done")
