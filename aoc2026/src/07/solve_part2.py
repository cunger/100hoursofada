import re


PATTERN_COORDINATE = r"at (\d+),(\d+)"
PATTERN_MOVE       = r"([+-])(\d+),([+-])(\d+) from ([A-Z]+)"
PATTERN_BETWEEN    = r"between ([A-Z]+) and ([A-Z]+)"


def reverse(sign):
    if sign == "+":
        return "-"
    if sign == "-":
        return "+"


#### Read instructions from input.

instructions = set()

with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        instructions.add(line.strip())


### Infer instructions.
inferred_instructions = set()

while True:
    ### Infer reversed instructions.

    for instruction in instructions:
        parts = instruction.split(" is ")
        left  = parts[0] # A
        right = parts[1]

        # If "A is X,Y from B", then "B is -X,-Y from A".
        match = re.search(PATTERN_MOVE, right)
        if match:
            sign1 = match.group(1)
            coor1 = match.group(2)
            sign2 = match.group(3)
            coor2 = match.group(4)
            right_ref = match.group(5) # B

            inferred_instructions.add(f"{right_ref} is {reverse(sign1)}{coor1},{reverse(sign2)}{coor2} from {left}")

        # If "A is between B and C", then "A is between C and B".
        match = re.search(PATTERN_BETWEEN, right)
        if match:
            right1_ref = match.group(1)
            right2_ref = match.group(2)

            inferred_instructions.add(f"{left} is between {right2_ref} and {right1_ref}")

    ### Infer transitive instructions.

    for instruction in instructions:
        parts = instruction.split(" is ")
        left  = parts[0] # A
        right = parts[1]

        # If "A is X1,Y1 from B" and "B is X2,Y2 from C",
        # then "A is X1+X2,Y1+Y2 from C" (and vice versa).
        match = re.search(PATTERN_MOVE, right)
        if match:
            x1 = int(f"{match.group(1)}{match.group(2)}")
            y1 = int(f"{match.group(3)}{match.group(4)}")
            right_ref = match.group(5) # B

            for other_instruction in instructions:
                if other_instruction == instruction:
                    continue

                other_parts = other_instruction.split(" is ")
                other_left  = other_parts[0] # B
                other_right = other_parts[1]
                other_match = re.search(PATTERN_MOVE, other_right)
                if other_match and other_left == right_ref:
                    x2 = int(f"{other_match.group(1)}{other_match.group(2)}")
                    y2 = int(f"{other_match.group(3)}{other_match.group(4)}")
                    other_right_ref = other_match.group(5) # C

                    if other_right_ref != left:
                        inferred_instructions.add(f"{left} is {x1+x2:+d},{y1+y2:+d} from {other_right_ref}")
                        inferred_instructions.add(f"{other_right_ref} is {-(x1+x2):+d},{-(y1+y2):+d} from {left}")

    ### Infer: If "A is between B and C" and "A is X,Y from B",
    ### then "C is X,Y from A" (and "A is -X,Y from C")
    ### and "C is 2X,2Y from B" (and "B is -2X,-2Y from C").

    for instruction in instructions:
        parts = instruction.split(" is ")
        left  = parts[0] # A
        right = parts[1]

        match = re.search(PATTERN_MOVE, right)
        if match:
            sign1 = match.group(1)
            coor1 = match.group(2)
            sign2 = match.group(3)
            coor2 = match.group(4)
            right_ref = match.group(5) # B

            for other_instruction in instructions:
                if other_instruction == instruction:
                    continue

                other_parts = other_instruction.split(" is ")
                other_left  = other_parts[0] # A
                other_right = other_parts[1]
                other_match = re.search(PATTERN_BETWEEN, other_right)
                if other_match:
                    other_right1_ref = other_match.group(1) # B
                    other_right2_ref = other_match.group(2) # C

                    if left == other_left and right_ref == other_right1_ref:
                        # C is X,Y from A (and A is -X,Y from C)
                        inferred_instructions.add(f"{other_right2_ref} is {sign1}{coor1},{sign2}{coor2} from {left}")
                        inferred_instructions.add(f"{left} is {reverse(sign1)}{coor1},{reverse(sign2)}{coor2} from {other_right2_ref}")
                        # C is 2X,2Y from B (and B is -2X,-2Y from C)
                        x = int(f"{sign1}{coor1}")
                        y = int(f"{sign2}{coor2}")
                        inferred_instructions.add(f"{other_right2_ref} is {2*x:+d},{2*y:+d} from {right_ref}")
                        inferred_instructions.add(f"{right_ref} is {-2*x:+d},{-2*y:+d} from {other_right2_ref}")

    ### Infer parallelogram:
    ### If "A is between B and C", "B is X,Y from B'",
    ### "C is X,Y from C'" and "D is between B' and C'",
    ### then "A is X,Y from D" (and "D is -X,-Y from A").
    ### Note:
    ### This part was missing from my solution and was added with Claude's help.

    offsets  = {}  # B: [(X, Y, B')] meaning "B is X,Y from B'"
    betweens = []  # (A, B, C) meaning "A is between B and C"
    midpoint = {}  # (B, C): [A]

    for instruction in instructions:
        left, right = instruction.split(" is ")

        match = re.search(PATTERN_MOVE, right)
        if match:
            x = int(f"{match.group(1)}{match.group(2)}")
            y = int(f"{match.group(3)}{match.group(4)}")
            offsets.setdefault(left, set()).add((x, y, match.group(5)))

        match = re.search(PATTERN_BETWEEN, right)
        if match:
            b, c = match.group(1), match.group(2)
            betweens.append((left, b, c))
            midpoint.setdefault((b, c), set()).add(left)
            midpoint.setdefault((c, b), set()).add(left)

    for a, b, c in betweens:
        for x1, y1, b_prime in offsets.get(b, ()):
            for x2, y2, c_prime in offsets.get(c, ()):
                if (x1, y1) != (x2, y2):
                    continue
                for d in midpoint.get((b_prime, c_prime), ()):
                    if d == a:
                        continue
                    inferred_instructions.add(f"{a} is {x1:+d},{y1:+d} from {d}")
                    inferred_instructions.add(f"{d} is {-x1:+d},{-y1:+d} from {a}")

    # Stop if nothing new was inferred.
    inferred_instructions -= instructions
    if not inferred_instructions:
        break

    # Otherwise add the newly inferred instructions to the existing ones.
    for instruction in inferred_instructions:
        instructions.add(instruction)


#### Determine which references refer to the same coordinates.

the_same = {}

def record_the_same(x, y):
    if x not in the_same:
        the_same[x] = []
    if y not in the_same:
        the_same[y] = []
    if y not in the_same[x]:
        the_same[x].append(y)
    if x not in the_same[y]:
        the_same[y].append(x)
    # and transitive equalities
    for same_as_x in the_same[x]:
        if y not in the_same[same_as_x]:
            the_same[same_as_x].append(y)
    for same_as_y in the_same[y]:
        if x not in the_same[same_as_y]:
            the_same[same_as_y].append(x)

for instruction in instructions:
    parts = instruction.split(" is ")
    left  = parts[0] # A
    right = parts[1]
    match = re.search(PATTERN_MOVE, right)
    if match: # A is X,Y from B
        sign1 = match.group(1)
        coor1 = match.group(2)
        sign2 = match.group(3)
        coor2 = match.group(4)
        right_ref = match.group(5) # B

        if int(coor1) == 0 and int(coor2) == 0:
            record_the_same(left, right_ref)

        for other_instruction in instructions:
            if other_instruction == instruction:
                continue

            other_parts = other_instruction.split(" is ")
            other_left  = other_parts[0]
            other_right = other_parts[1]
            other_match = re.search(PATTERN_MOVE, other_right)
            if other_match:
                other_right_ref = other_match.group(5)
                # A is X,Y from C
                if instruction.replace(right_ref, other_right_ref) == other_instruction:
                    record_the_same(right_ref, other_right_ref)
                # C is X,Y from B
                if instruction.replace(left, other_left) == other_instruction:
                    record_the_same(left, other_left)

    # A is between B and C
    match = re.search(PATTERN_BETWEEN, right)
    if match:
        right1_ref = match.group(1)
        right2_ref = match.group(2)

        for other_instruction in instructions:
            if other_instruction == instruction:
                continue

            other_parts = other_instruction.split(" is ")
            other_left  = other_parts[0]
            other_right = other_parts[1]
            other_match = re.search(PATTERN_BETWEEN, other_right)
            if other_match:
                other_right1_ref = other_match.group(1)
                other_right2_ref = other_match.group(2)
                # D is between B and C => A = D
                if right1_ref == other_right1_ref and right2_ref == other_right2_ref:
                    record_the_same(left, other_left)
                # A is between D and C => B = D
                if left == other_left and right2_ref == other_right2_ref:
                    record_the_same(right1_ref, other_right1_ref)
                # A is between B and D => C = D
                if left == other_left and right1_ref == other_right1_ref:
                    record_the_same(right2_ref, other_right2_ref)


### Resolve references to coordinates bottom up:
### Start from given coordinates, in all other instructions resolve
### those references that can be resolved, and repeat.

instructions = list(instructions)
resolved = {}
iterations = 0
num_resolved = 0

def record_resolved(x, coords):
    # record x as resolved
    resolved[x] = coords
    # record all references as resolved that are the same as x
    if x in the_same:
        for y in the_same[x]:
            resolved[y] = coords

while True:
    iterations += 1

    for i, instruction in enumerate(instructions):
        parts = instruction.split(" is ")
        left  = parts[0]
        right = parts[1]
        match = re.search(PATTERN_COORDINATE, right)
        if match:
            coords = (int(match.group(1)), int(match.group(2)))
            record_resolved(left, coords)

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

                record_resolved(left, (x, y))
                instructions[i] = f"{left} is at {x},{y}"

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

                record_resolved(right_ref, (x, y))

        match = re.search(PATTERN_BETWEEN, right)
        if match:
            right1_ref = match.group(1)
            right2_ref = match.group(2)

            if right1_ref in resolved and right2_ref in resolved:
                coord1 = resolved[right1_ref]
                coord2 = resolved[right2_ref]

                coords = ((coord1[0] + coord2[0]) / 2, (coord1[1] + coord2[1]) / 2)
                record_resolved(left, coords)
                instructions[i] = f"{left} is at {coords[0]},{coords[1]}"

            if left in resolved and right1_ref in resolved:
                coord1 = resolved[left]
                coord2 = resolved[right1_ref]

                coords = (2 * coord1[0] - coord2[0], 2 * coord1[1] - coord2[1])
                record_resolved(right2_ref, coords)

            if left in resolved and right2_ref in resolved:
                coord1 = resolved[left]
                coord2 = resolved[right2_ref]

                coords = (2 * coord1[0] - coord2[0], 2 * coord1[1] - coord2[1])
                record_resolved(right1_ref, coords)

    # Stop when there's nothing more to resolve.
    if len(resolved.keys()) == num_resolved:
        break

    num_resolved = len(resolved.keys())


### Print solution.

print(f"{num_resolved} resolved")
print(f"{iterations} iterations")

with open("temp.txt", "w", encoding="utf-8") as file:
    for instruction in instructions:
        file.write(f"{instruction}\n")

with open("resolved.txt", "w", encoding="utf-8") as file:
    for left, right in resolved.items():
        file.write(f"{left} {right}\n")

print(resolved["X"])
