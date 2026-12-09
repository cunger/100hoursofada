import re

instructions = {}

PATTERN_COORDINATE = r"at (\d+),(\d+)"
PATTERN_MOVE       = r"([+-])(\d+),([+-])(\d+) from ([A-Z]+)"
PATTERN_BETWEEN    = r"between ([A-Z]+) and ([A-Z]+)"

def resolve(key):
    instruction = instructions[key]

    match = re.search(PATTERN_COORDINATE, instruction)
    if match:
        return (int(match.group(1)), int(match.group(2)))
    
    match = re.search(PATTERN_MOVE, instruction)
    if match:
        coord = resolve(match.group(5))

        if match.group(1) == "+":
            x = coord[0] + int(match.group(2))
        if match.group(1) == "-":
            x = coord[0] - int(match.group(2))
        if match.group(3) == "+":
            y = coord[1] + int(match.group(4))
        if match.group(3) == "-":
            y = coord[1] - int(match.group(4))
    
        return (x, y)
    
    match = re.search(PATTERN_BETWEEN, instruction)
    if match:
        coord1 = resolve(match.group(1))
        coord2 = resolve(match.group(2))

        return ((coord1[0] + coord2[0]) / 2, (coord1[1] + coord2[1]) / 2)

with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        parts = line.split(" is ")
        instructions[parts[0]] = parts[1].strip()

solution_part1 = resolve("SHOVEL")
print(solution_part1)
# 12663,19080
