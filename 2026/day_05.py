import sys

input = sys.stdin.readline()
buttons = []
for button_str in input.split():
    button_str = button_str[1:-1]
    if "*" in button_str:
        buttons.append(lambda x, arg=int(button_str[1:]): x * arg)
    elif "/" in button_str:
        buttons.append(lambda x, arg=int(button_str[1:]): x // arg)
    elif "->" in button_str:
        src, dst = button_str.split("->")
        buttons.append(lambda x, src=src, dst=dst: int(str(x).replace(src, dst)))
    elif button_str == "oct":
        buttons.append(lambda x: int(f"{x:o}"))
    elif button_str == "bksp":
        buttons.append(lambda x: x // 10)
    else:
        buttons.append(lambda x, arg=int(button_str): x * 10 + arg)

seen = {0}
frontier = [0]
for _ in range(3):
    frontier = [
        y for x in frontier for button in buttons if (y := button(x)) not in seen
    ]
    seen.update(frontier)

print(sum(seen))

seen = {0}
frontier = [0]
while frontier:
    frontier = [
        y
        for x in frontier
        for button in buttons
        if (y := button(x)) not in seen and len(str(y)) < 5
    ]
    seen.update(frontier)
print(sum(seen))
