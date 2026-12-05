from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_02.py")

expect(
    "roygbv",
    11,
    None,
)

expect(
    "rybryb",
    None,
    32,
)

expect(
    "groovyyoyo",
    None,
    55,
)

expect(
    Path("02_input.txt").read_text(),
    3341,
    5497,
)

print("done")
