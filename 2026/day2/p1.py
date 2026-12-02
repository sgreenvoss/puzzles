
input = "input-real.txt"
total_steps = 0
order = "roygbv"

with open(input, "r") as f:
    for program in f:
        print(program)

        current_pos = 0

        for ch in program:
            print(ch)
            print(order.index(ch))
            new_pos = order.index(ch)
            if new_pos <= current_pos:
                total_steps += len(order) - (current_pos - new_pos)
            else:
                total_steps += new_pos - current_pos
            print(total_steps, current_pos, new_pos)
            current_pos = new_pos

