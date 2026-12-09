
# TODO resolve from bottom up, i.e. start from given coords,
# replace them in all other instructions, take those that
# can be reolved, replace them, etc.

import random
import re

PATTERN_COORDINATE = r"at (\d+),(\d+)"
PATTERN_MOVE       = r"([+-])(\d+),([+-])(\d+) from ([A-Z]+)"
PATTERN_BETWEEN    = r"between ([A-Z]+) and ([A-Z]+)"
PATTERN_NEXT_TO    = r"next to ([A-Z]+) and ([A-Z]+)"

instructions = {}

def record(key, value):
    if key not in instructions:
        instructions[key] = []
    instructions[key].append(value)

resolved = {}

def resolve(key, parent):
    values = instructions[key]

    print(f"{key} --> {values}")

    if key in resolved:
        return resolved[key]

    value = random.choice(values)
    if f" {parent}" in value:
        return

    match = re.search(PATTERN_COORDINATE, value)
    if match:
        coords = (int(match.group(1)), int(match.group(2)))
        resolved[key] = coords
        return coords
    
    match = re.search(PATTERN_MOVE, value)
    if match:
        coord = resolve(match.group(5), key)

        if coord is None:
            return

        if match.group(1) == "+":
            x = coord[0] + int(match.group(2))
        if match.group(1) == "-":
            x = coord[0] - int(match.group(2))
        if match.group(3) == "+":
            y = coord[1] + int(match.group(4))
        if match.group(3) == "-":
            y = coord[1] - int(match.group(4))
    
        resolved[key] = (x, y)
        return (x, y)
    
    match = re.search(PATTERN_BETWEEN, value)
    if match:
        coord1 = resolve(match.group(1), key)
        coord2 = resolve(match.group(2), key)

        if coord1 is None or coord2 is None:
            return

        coords = ((coord1[0] + coord2[0]) / 2, (coord1[1] + coord2[1]) / 2)
        resolved[key] = coords
        return coords
    
    match = re.search(PATTERN_NEXT_TO, value)
    if match:
        coord1 = resolve(match.group(1), key)
        coord2 = resolve(match.group(2), key)

        if coord1 is None or coord2 is None:
            return

        coords = (2 * coord1[0] - coord2[0], 2 * coord1[1] - coord2[1])
        resolved[key] = coords
        return coords


with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        parts = line.split(" is ")
        left  = parts[0]
        right = parts[1].strip()

        # instruction as is
        record(left, right)

        # reversed instruction if it's a relative coordinate
        match = re.search(PATTERN_MOVE, right)
        if match:
            ref = match.group(5)
            rev = ""

            if match.group(1) == "+":
                rev = rev + "-" + match.group(2)
            if match.group(1) == "-":
                rev = rev + "+" + match.group(2)
            rev = rev + ","
            if match.group(3) == "+":
                rev = rev + "-" + match.group(4)
            if match.group(3) == "-":
                rev = rev + "+" + match.group(4)
            rev = rev + " from " + left
    
            record(ref, rev)
    
        # reversed instruction if it's an inbetween
        match = re.search(PATTERN_BETWEEN, right)
        if match:
            ref1 = match.group(1)
            ref2 = match.group(2)

            record(ref1, f"is next to {left} and {ref2}")
            record(ref2, f"is next to {left} and {ref1}")


solution_part2 = resolve("VSPWBT", "NONE")
print(solution_part2)
