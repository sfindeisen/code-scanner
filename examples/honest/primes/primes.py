"""Print the primes below a limit."""

import sys


def primes(limit):
    composite = set()
    for number in range(2, limit):
        if number not in composite:
            yield number
            composite.update(range(number * number, limit, number))


if __name__ == "__main__":
    print(*primes(int(sys.argv[1])))
