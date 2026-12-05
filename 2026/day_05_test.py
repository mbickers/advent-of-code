from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_05.py")

expect(
    "[9] [*9] [/2] [1->9] [oct] [bksp]",
    4268,
    35332647,
)

expect(
    Path("05_input.txt").read_text(),
    None,
    None,
)

print("done")
