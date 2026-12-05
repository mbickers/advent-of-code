import os
import subprocess
import sys
from collections import deque
from tempfile import TemporaryFile


def expect(program, input: str, want_a, want_b):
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

    print("program output:", flush=True)
    answers = deque(maxlen=2)
    with TemporaryFile(mode="w+t") as program_input:
        program_input.write(input)
        program_input.seek(0)
        with subprocess.Popen(
            [sys.executable, "-u", program],
            stdin=program_input,
            stdout=subprocess.PIPE,
            text=True,
            env={**os.environ, "PYTHON_COLORS": "1"},
        ) as process:
            for line in process.stdout:
                print(line, end="", flush=True)
                answers.append(line.rstrip("\n"))
    if process.returncode:
        raise SystemExit(process.returncode)

    print("results:")
    a, b = answers
    for part, got, want in (("a", a, want_a), ("b", b, want_b)):
        message = f"part {part}: {got}"
        got = int(got)
        if want != None:
            if got == want:
                message += " (pass)"
            else:
                message += f", wanted {want} (fail)"
                raise ValueError(message)
        print("  ", message)
    print()
