input = "input-real.txt"
total_steps = 0
order = "roygbv"
verbose = 0


def take_max(c, counts):
    splt = order.index(c) + 1
    # this is so silly, but for example, given input o, we 
    # should first try o and then r, so we start by iterating through
    # "or", then go reverse through the rest of the order string ("vbgy")
    # that's done with this goofy concatenation here :)

    # this makes sure we check in order of optimality
    for char in order[:splt][::-1] + order[splt:][::-1]:
        if verbose: print(f"char is {c}, considering {char}")

        if char in counts and counts[char] > 0:
            # if we find one that exists, immediately take it, decrement counts
            # (it's mutable so it's chill) and return the selected char
            counts[char] -= 1
            if verbose: print("go for that.")
            return char
        
        

with open(input, "r") as f:
    for program in f:
        counts = dict()

        current_pos = 0

        # there's probably a better way to do this i feel like i write these
        # lines literally every time i'm writing python
        for ch in program:
            if ch in counts:
                counts[ch] += 1
            else:
                counts[ch] = 1

        total_instrs = len(program)

        current_state = "r"
        for i in range(total_instrs):
            c = take_max(current_state, counts)

            # now basically the same code
            new_pos = order.index(c)
            if new_pos <= current_pos:
                total_steps += len(order) - (current_pos - new_pos)
            else:
                total_steps += new_pos - current_pos
            if verbose: print(total_steps, current_pos, new_pos)

            current_pos = new_pos
            current_state = order[new_pos]

        print(f"final answer: {total_steps}")
 