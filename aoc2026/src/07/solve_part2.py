import re

PATTERN_COORDINATE = r"at (\d+),(\d+)"
PATTERN_MOVE       = r"([+-])(\d+),([+-])(\d+) from ([A-Z]+)"
PATTERN_BETWEEN    = r"between ([A-Z]+) and ([A-Z]+)"

instructions = {}

with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        parts = line.split(" is ")
        if parts[0] not in instructions:
            instructions[parts[0]] = []
        instructions[parts[0]].append(parts[1].strip())

resolved = {}
the_same = {}
iterations = 0
num_resolved = 0

while "X" not in resolved:
    iterations += 1

    # resolve from bottom up: start from given coordinates,
    # replace them in all other instructions, take those that
    # can be resolved, replace them, etc.

    for left, rights in instructions.items():
        for right in rights:
            match = re.search(PATTERN_COORDINATE, right)
            if match:
                coords = (int(match.group(1)), int(match.group(2)))
                resolved[left] = coords
                instructions[left] = f"at {coords[0]},{coords[1]}"

            match = re.search(PATTERN_MOVE, right)
            if match:
                right_ref = match.group(5)

                if right_ref in resolved:
                    coord = resolved[right_ref]

                    if match.group(1) == "+":
                        x = coord[0] + int(match.group(2))
                    if match.group(1) == "-":
                        x = coord[0] - int(match.group(2))
                    if match.group(3) == "+":
                        y = coord[1] + int(match.group(4))
                    if match.group(3) == "-":
                        y = coord[1] - int(match.group(4))

                    resolved[left] = (x, y)
                    instructions[left] = f"at {x},{y}"

                if left in resolved:
                    coord = resolved[left]

                    if match.group(1) == "+":
                        x = coord[0] - int(match.group(2))
                    if match.group(1) == "-":
                        x = coord[0] + int(match.group(2))
                    if match.group(3) == "+":
                        y = coord[1] - int(match.group(4))
                    if match.group(3) == "-":
                        y = coord[1] + int(match.group(4))

                    resolved[right_ref] = (x, y)

            match = re.search(PATTERN_BETWEEN, right)
            if match:
                right1_ref = match.group(1)
                right2_ref = match.group(2)

                if right1_ref in resolved and right2_ref in resolved:
                    coord1 = resolved[right1_ref]
                    coord2 = resolved[right2_ref]

                    coords = ((coord1[0] + coord2[0]) / 2, (coord1[1] + coord2[1]) / 2)
                    resolved[left] = coords
                    instructions[left] = f"at {coords[0]},{coords[1]}"

                if left in resolved and right1_ref in resolved:
                    coord1 = resolved[left]
                    coord2 = resolved[right1_ref]

                    coords = (2 * coord1[0] - coord2[0], 2 * coord1[1] - coord2[1])
                    resolved[right2_ref] = coords

                if left in resolved and right2_ref in resolved:
                    coord1 = resolved[left]
                    coord2 = resolved[right2_ref]

                    coords = (2 * coord1[0] - coord2[0], 2 * coord1[1] - coord2[1])
                    resolved[right1_ref] = coords

    # Stop when there's nothing more to resolve.
    if len(resolved.keys()) == num_resolved:
        break

    num_resolved = len(resolved.keys())


print(f"{num_resolved} resolved")
print(f"{iterations} iterations")

with open("temp.txt", "w", encoding="utf-8") as file:
    for left, right in instructions.items():
        file.write(f"{left} is {right}\n")

with open("resolved.txt", "w", encoding="utf-8") as file:
    for left, right in resolved.items():
        file.write(f"{left} {right}\n")

print(resolved["X"])
