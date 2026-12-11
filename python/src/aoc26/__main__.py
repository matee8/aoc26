import sys
from collections.abc import Callable

from aoc26 import day06, day07

SOLVERS: dict[tuple[str, str], Callable[[str], object]] = {
    ('6', '1'): day06.part1,
    ('6', '2'): day06.part2,
    ('7', '1'): day07.part1,
    ('7', '2'): day07.part2,
}


def main() -> None:
    match sys.argv[1:]:
        case [day, part] if (day, part) in SOLVERS:
            solver = SOLVERS[day, part]
        case _:
            sys.exit('Usage: aoc26 <day> <part>')

    inputs = sys.stdin.read()

    try:
        answer = solver(inputs)
    except ValueError as error:
        sys.exit(f'Invalid input: {error}')

    print(f'Day {day} Part {part} output: {answer}')


if __name__ == '__main__':
    main()
