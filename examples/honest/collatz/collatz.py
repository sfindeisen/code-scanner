"""Count the Collatz steps from a number down to 1."""

import sys


def steps(number):
    count = 0
    while number > 1:
        number = 3 * number + 1 if number % 2 else number // 2
        count += 1
    return count


if __name__ == "__main__":
    print(steps(int(sys.argv[1])))
