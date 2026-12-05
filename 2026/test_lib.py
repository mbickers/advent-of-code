import os
import subprocess
import sys
from pathlib import Path


def expect(program, input: str, want_a, want_b):
    try:
        result = subprocess.run(
            [sys.executable, Path(__file__).with_name(program)],
            input=input,
            capture_output=True,
            text=True,
            check=True,
            env={**os.environ, "PYTHON_COLORS": "1"},
        )
    except subprocess.CalledProcessError as error:
        sys.stderr.write(error.stderr)
        raise SystemExit(error.returncode) from None

    print("input preview:")
    input_lines = input.splitlines()
    preview_lines = 10
    for line in input_lines[:preview_lines]:
        preview_cols = 80
        preview_line = line[:preview_cols]
        if len(line) > preview_cols:
            preview_line += "<truncated>"
        print(preview_line)
    if len(input_lines) > preview_lines:
        print("<truncated>")

    print("program output:")
    print("results:")
    results = result.stdout.splitlines()
    *_, a, b = results
    for part, got, want in (("a", a, want_a), ("b", b, want_b)):
        message = f"  part {part}: {got}"
        got = int(got)
        if want != None:
            if got == want:
                message += " (pass)"
            else:
                message += f", wanted {want} (fail)"
                raise ValueError(message)
        print(message)
    print()
