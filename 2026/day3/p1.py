input = "input-real.txt"

# guaranteed to be a square? not necessarily
X = 0
Y = 0


def test_spot(x, y):
    return (x >= 0 and x < X and y >= 0 and y < Y)

with open(input, "r") as f:
    X = len(f.readlines()[0].strip())
    f.seek(0)
    Y = sum(1 for _ in f)
    print(X,Y)

    f.seek(0)
    matrix = [[0] * X for _ in range(Y)]

    r, c = 0, 0
    for line in f:
        print(line)
        c = 0
        for ch in line:
            if ch != '\n':
                matrix[r][c] = ch
                c += 1
        print(matrix[r])
        r += 1


    squares = 0
    for y in range(Y):
        #print(matrix[y])
        for x in range(X):
            #print(f"checking x, y: {x}, {y}\n")
            if matrix[y][x] == '#':
                for v in range(x + 1, X):
                    #print(f"checking matrix at {v}, {y}")
                    if matrix[y][v] == "#":
                        #print("yes")
                        # lower left corner
                        difference = v - x
                        #print(f"difference is {difference}")
                        ll = test_spot(x, y + difference) and matrix[y+difference][x] == "#"
                        lr = test_spot(x + difference, y + difference) and matrix[y+difference][x+difference] == "#"
                        #print(f"looking at {x, y+difference}: {ll} and {x+difference, y+difference}: {lr}")
                        if ll and lr:
                            print("yay\n")
                            squares += 1
    print(squares)
