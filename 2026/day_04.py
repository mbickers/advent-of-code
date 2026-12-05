import sys

lines = sys.stdin.readlines()


def num_instructions(barcode):
    for trial_length in range(1, len(barcode) + 1):
        instructions = ["?"] * trial_length
        for pos in range(len(barcode)):
            if barcode[pos] != "?":
                if instructions[pos % trial_length] == "?":
                    instructions[pos % trial_length] = barcode[pos]
                elif instructions[pos % trial_length] != barcode[pos]:
                    break
        else:
            return trial_length
    raise ValueError


print(sum(num_instructions(line.strip()) for line in lines))
print(num_instructions("".join(lines).replace("\n", "")))
