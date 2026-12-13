from functools import partial
from pathlib import Path

from test_lib import expect

expect = partial(expect, "day_08.py")

expect(
    """\
Seed: abcde
Password start: 60
Password length: 8
""",
    "dceacbed",
    "edebcaac",
)

expect(
    Path("08_input.txt").read_text(),
    "kpsjpdjmkpdqvmkp",
    "vmmjdpsjqvpkmjds",
)

print("done")
